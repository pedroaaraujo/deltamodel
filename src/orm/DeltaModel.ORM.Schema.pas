unit DeltaModel.ORM.Schema;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, StrUtils, Variants, TypInfo, fgl,
  DeltaModel, DeltaModel.Fields,
  DeltaModel.ORM.Types, DeltaModel.ORM.Interfaces, DeltaModel.ORM.DDL;

type
  { TDeltaORMSchema: Dialect-agnostic database migration planner and runner }
  TDeltaORMSchema = class
  private
    type TTableList = specialize TFPGObjectList<TDeltaModel>;
  private
    FConnection: IDeltaConnection;
    FModels: TTableList;
    FDBTables: TStringList;
    FSQL: TStringList;
    FConstraints: TStringList;
    FForeignKeys: TStringList;
    { Table of each FForeignKeys item (same index); Objects = 1 when the FK
      targets the primary key of a registered model (indexed at creation). }
    FForeignKeyTables: TStringList;
    { Referenced table of each FForeignKeys item (same index); filled only when
      the planner needs it (existing table, or inline FK without FK-checks). }
    FForeignKeyTargets: TStringList;
    { Existing single-column FKs as 'table|column|reftable|refcolumn' (lower). }
    FExistingFKs: TStringList;
    FExistingFKsLoaded: Boolean;
    FExistingFKsBulk: Boolean;
    FForeignKeyChecksOff: Boolean;
    { New table name -> index of its CREATE TABLE statement in FSQL. }
    FCreateStatements: TStringList;
    FDatabaseVersion: Int64;
    FServerInfo: TDeltaServerInfo;
    procedure CreateTables;
    procedure CollectForeignKeyFields(AModel: TDeltaModel; AFields: TList);
    function TablesInCreationOrder: TList;
    procedure AlterTables;
    procedure CreateConstraints;
    procedure CreateForeignKeys;
    procedure LoadExistingForeignKeys;
    function ReferencesPrimaryKey(AField: TDeltaField): Boolean;
    function ForeignKeyAlreadyExists(const ATable, AColumn, ARefTable,
      ARefColumn: string): Boolean;
    procedure AppendForeignKeyStatements;
    procedure CreateIndexes;
    procedure EnsureMigrationTable;
    function ReadDatabaseVersion: Int64;
    function MigrationChecksum(ACount: Integer): string;
  public
    property SQL: TStringList read FSQL;
    { Version of the last successfully applied PrepareDB migration. }
    property DatabaseVersion: Int64 read FDatabaseVersion;
    procedure RegisterModel(Model: TDeltaModel); overload;
    procedure RegisterModel(ModelClass: TDeltaModelClass); overload;
    procedure PrepareDB(Persist: Boolean);
    constructor Create(const AConnection: IDeltaConnection);
    destructor Destroy; override;
  end;

implementation

const
  MIGRATION_TABLE = 'deltamodel_schema_migrations';

{ TDeltaORMSchema }

constructor TDeltaORMSchema.Create(const AConnection: IDeltaConnection);
begin
  inherited Create;
  FConnection := AConnection;
  FModels := TTableList.Create;
  FDBTables := TStringList.Create;
  FConstraints := TStringList.Create;
  FForeignKeys := TStringList.Create;
  FForeignKeyTables := TStringList.Create;
  FForeignKeyTargets := TStringList.Create;
  FExistingFKs := TStringList.Create;
  FCreateStatements := TStringList.Create;
  FSQL := TStringList.Create;
  FSQL.Delimiter := ';';
  FSQL.StrictDelimiter := True;
  FServerInfo := DefaultServerInfo;

  if FConnection <> nil then
    FConnection.GetTableNames(FDBTables);
end;

destructor TDeltaORMSchema.Destroy;
begin
  FModels.Free;
  FDBTables.Free;
  FSQL.Free;
  FConstraints.Free;
  FForeignKeys.Free;
  FForeignKeyTables.Free;
  FForeignKeyTargets.Free;
  FExistingFKs.Free;
  FCreateStatements.Free;
  inherited Destroy;
end;

procedure TDeltaORMSchema.CollectForeignKeyFields(AModel: TDeltaModel;
  AFields: TList);
var
  J, Count: Integer;
  Props: PPropList;
  Value: TObject;
begin
  Count := GetPropList(AModel.ClassInfo, tkProperties, nil);
  if Count = 0 then
    Exit;
  GetMem(Props, Count * SizeOf(Pointer));
  try
    GetPropList(AModel.ClassInfo, tkProperties, Props, False);
    for J := 0 to Count - 1 do
    begin
      if (Props^[J]^.PropType^.Kind <> tkClass) or (Props^[J]^.GetProc = nil) then
        Continue;
      Value := GetObjectProp(AModel, Props^[J]);
      if (Value is TDeltaField) and (not TDeltaField(Value).IsVirtual) and
         (TDeltaField(Value).ForeignKey.ReferencesTable <> nil) then
        AFields.Add(Value);
    end;
  finally
    FreeMem(Props);
  end;
end;

{ New models, referenced tables first, so that a dialect without a session
  switch for FK validation can declare the FK inside the CREATE TABLE. Only
  FKs to the primary key of another new model count as dependencies; a cycle
  is broken where it is found and that FK stays in ALTER TABLE. }
function TDeltaORMSchema.TablesInCreationOrder: TList;
var
  NewModels: TList;
  State: array of Byte;
  DDL: IDeltaDDLDialect;
  I: Integer;

  function IndexOfClass(AClass: TClass): Integer;
  var
    K: Integer;
  begin
    for K := 0 to NewModels.Count - 1 do
      if TDeltaModel(NewModels[K]).ClassType = AClass then
        Exit(K);
    Result := -1;
  end;

  procedure Visit(AIndex: Integer);
  var
    K, T: Integer;
    Fields: TList;
    Field: TDeltaField;
  begin
    State[AIndex] := 1;
    Fields := TList.Create;
    try
      CollectForeignKeyFields(TDeltaModel(NewModels[AIndex]), Fields);
      for K := 0 to Fields.Count - 1 do
      begin
        Field := TDeltaField(Fields[K]);
        if not ReferencesPrimaryKey(Field) then
          Continue;
        T := IndexOfClass(Field.ForeignKey.ReferencesTable);
        if (T >= 0) and (State[T] = 0) then
          Visit(T);
      end;
    finally
      Fields.Free;
    end;
    State[AIndex] := 2;
    Result.Add(NewModels[AIndex]);
  end;

begin
  DDL := FConnection.Dialect.DDL;
  Result := TList.Create;
  NewModels := TList.Create;
  try
    for I := 0 to Pred(FModels.Count) do
      if FDBTables.IndexOf(FModels.Items[I].TableName) = -1 then
        NewModels.Add(FModels.Items[I]);
    if (not DDL.SupportsInlineForeignKeys) or (DDL.ForeignKeyChecksSQL(False) <> '') then
    begin
      Result.Assign(NewModels);
      Exit;
    end;
    SetLength(State, NewModels.Count);
    for I := 0 to NewModels.Count - 1 do
      State[I] := 0;
    for I := 0 to NewModels.Count - 1 do
      if State[I] = 0 then
        Visit(I);
  finally
    NewModels.Free;
  end;
end;

procedure TDeltaORMSchema.CreateTables;
var
  I: Integer;
  Obj: TDeltaModel;
  DDL: IDeltaDDLDialect;
  Order: TList;
begin
  DDL := FConnection.Dialect.DDL;
  Order := TablesInCreationOrder;
  try
    for I := 0 to Pred(Order.Count) do
    begin
      Obj := TDeltaModel(Order[I]);
      FCreateStatements.AddObject(Obj.TableName, TObject(PtrInt(
        FSQL.Add(TDDLBuilder.CreateTableAndFields(Obj, FConstraints, DDL, False, FServerInfo)))));
    end;
  finally
    Order.Free;
  end;
end;

procedure TDeltaORMSchema.AlterTables;
var
  I, F: Integer;
  Obj: TDeltaModel;
  FieldList: TStringList;
  RS: IDeltaResultSet;
  DDL: IDeltaDDLDialect;
begin
  DDL := FConnection.Dialect.DDL;
  for I := 0 to Pred(FModels.Count) do
  begin
    Obj := FModels.Items[I];
    if FDBTables.IndexOf(Obj.TableName) = -1 then
      Continue;

    FieldList := TStringList.Create;
    try
      RS := FConnection.ExecuteQuery(
        'SELECT * FROM ' + Obj.TableName + sLineBreak + 'WHERE 1 = 0');
      try
        for F := 0 to RS.FieldCount - 1 do
          FieldList.Add(RS.FieldName(F));
      finally
        RS.Close;
      end;

      TDDLBuilder.AddFieldStatements(Obj, DDL, FieldList, FConstraints, FSQL, False, FServerInfo);
    finally
      FieldList.Free;
    end;
  end;
end;

procedure TDeltaORMSchema.CreateConstraints;
var
  I: Integer;
  S: string;
begin
  for I := 0 to Pred(FConstraints.Count) do
  begin
    S := FConstraints[I];
    if not S.IsEmpty then
      FSQL.Add(S);
  end;
end;

procedure TDeltaORMSchema.CreateForeignKeys;
var
  I, J, Count: Integer;
  Props: PPropList;
  Obj: TDeltaModel;
  Value: TObject;
  Field: TDeltaField;
  DDL: IDeltaDDLDialect;
  Intro: IDeltaSchemaIntrospector;
  RefTable: string;
  NeedTargets: Boolean;
begin
  DDL := FConnection.Dialect.DDL;
  Intro := FConnection.Dialect.Introspector;
  NeedTargets := DDL.SupportsInlineForeignKeys and (DDL.ForeignKeyChecksSQL(False) = '');

  for I := 0 to FModels.Count - 1 do
  begin
    Obj := FModels[I];
    if DDL.InlineConstraintsInCreateTable and (FDBTables.IndexOf(Obj.TableName) = -1) then
      Continue;

    Count := GetPropList(Obj.ClassInfo, tkProperties, nil);
    if Count = 0 then
      Continue;

    GetMem(Props, Count * SizeOf(Pointer));
    try
      GetPropList(Obj.ClassInfo, tkProperties, Props, False);
      for J := 0 to Count - 1 do
      begin
        if (Props^[J]^.PropType^.Kind <> tkClass) or (Props^[J]^.GetProc = nil) then
          Continue;
        Value := GetObjectProp(Obj, Props^[J]);
        if not (Value is TDeltaField) then
          Continue;
        Field := TDeltaField(Value);
        if Field.IsVirtual or (Field.ForeignKey.ReferencesTable = nil) then
          Continue;

        RefTable := '';
        if (FDBTables.IndexOf(Obj.TableName) > -1) or NeedTargets then
          RefTable := TDDLBuilder.ReferencedTableName(Field);
        if FDBTables.IndexOf(Obj.TableName) > -1 then
        begin
          if ForeignKeyAlreadyExists(Obj.TableName, Field.FieldName,
               RefTable, Field.ForeignKey.ReferencesField) then
            Continue;
        end;

        if not DDL.SupportsAlterAddForeignKey then
          raise Exception.CreateFmt(
            '%s: adding foreign key %s.%s requires rebuilding the table. No migration was executed.',
            [FConnection.Dialect.Name, Obj.TableName, Field.FieldName]);

        FForeignKeys.Add(TDDLBuilder.ForeignKeyDDL(Obj.TableName, Field, DDL));
        FForeignKeyTargets.Add(RefTable);
        FForeignKeyTables.AddObject(Obj.TableName,
          TObject(PtrInt(Ord(ReferencesPrimaryKey(Field)))));
      end;
    finally
      FreeMem(Props);
    end;
  end;
end;

procedure TDeltaORMSchema.LoadExistingForeignKeys;
var
  SQLText, Key, ConstraintKey: string;
  RS: IDeltaResultSet;
  Rows, Constraints: TStringList;
  I, Idx: Integer;
begin
  FExistingFKsLoaded := True;
  FExistingFKsBulk := False;
  FExistingFKs.Clear;
  SQLText := FConnection.Dialect.Introspector.AllForeignKeysSQL;
  if SQLText.IsEmpty then
    Exit;

  Rows := TStringList.Create;
  Constraints := TStringList.Create;
  try
    // Constraint -> number of columns, to keep only single-column FKs
    // (same rule as ForeignKeysSQL per table).
    Constraints.Sorted := True;
    Constraints.CaseSensitive := False;
    RS := FConnection.ExecuteQuery(SQLText);
    try
      while RS.Next do
      begin
        ConstraintKey := RS.AsString('source_table') + '|' + RS.AsString('constraint_name');
        Key := LowerCase(RS.AsString('source_table') + '|' + RS.AsString('source_column') +
          '|' + RS.AsString('target_table') + '|' + RS.AsString('target_column'));
        Rows.Add(ConstraintKey + #9 + Key);
        Idx := Constraints.IndexOf(ConstraintKey);
        if Idx < 0 then
          Constraints.AddObject(ConstraintKey, TObject(PtrInt(1)))
        else
          Constraints.Objects[Idx] := TObject(PtrInt(Constraints.Objects[Idx]) + 1);
      end;
    finally
      RS.Close;
    end;

    FExistingFKs.Sorted := True;
    FExistingFKs.Duplicates := dupIgnore;
    FExistingFKs.CaseSensitive := True;
    for I := 0 to Rows.Count - 1 do
    begin
      ConstraintKey := Copy(Rows[I], 1, Pos(#9, Rows[I]) - 1);
      if PtrInt(Constraints.Objects[Constraints.IndexOf(ConstraintKey)]) = 1 then
        FExistingFKs.Add(Copy(Rows[I], Pos(#9, Rows[I]) + 1, MaxInt));
    end;
    FExistingFKsBulk := True;
  finally
    Constraints.Free;
    Rows.Free;
  end;
end;

function TDeltaORMSchema.ReferencesPrimaryKey(AField: TDeltaField): Boolean;
var
  I, J: Integer;
  Target: TDeltaModel;
begin
  Result := False;
  for I := 0 to FModels.Count - 1 do
  begin
    Target := FModels[I];
    if Target.ClassType <> AField.ForeignKey.ReferencesTable then
      Continue;
    for J := 0 to Target.FieldList.Count - 1 do
      if SameText(Target.FieldList[J].FieldName, AField.ForeignKey.ReferencesField) then
        Exit(dboPrimaryKey in Target.FieldList[J].DBOptions);
    Exit;
  end;
end;

function TDeltaORMSchema.ForeignKeyAlreadyExists(const ATable, AColumn,
  ARefTable, ARefColumn: string): Boolean;
begin
  if not FExistingFKsLoaded then
    LoadExistingForeignKeys;
  if FExistingFKsBulk then
    Result := FExistingFKs.IndexOf(LowerCase(ATable + '|' + AColumn + '|' +
      ARefTable + '|' + ARefColumn)) >= 0
  else
    Result := FConnection.Dialect.Introspector.ForeignKeyExists(FConnection,
      ATable, AColumn, ARefTable, ARefColumn);
end;

procedure TDeltaORMSchema.AppendForeignKeyStatements;
var
  DDL: IDeltaDDLDialect;
  Pending, Tables, Clauses: TStringList;
  I, J, Idx, P, FirstCreate, LastCreate, TargetIdx: Integer;
  Prefix, Stmt, CreateSQL, OffSQL: string;
begin
  DDL := FConnection.Dialect.DDL;
  OffSQL := DDL.ForeignKeyChecksSQL(False);
  Pending := TStringList.Create;
  Tables := TStringList.Create;
  Clauses := TStringList.Create;
  try
    // 1) Table created in this run: its FKs go inside its own CREATE TABLE
    //    (no ALTER, no table rebuild). Only FKs to a primary key: any other
    //    target column is indexed by a later statement, and the server rejects
    //    an FK to an unindexed column.
    //    With a session switch (MySQL) validation is off while the tables are
    //    created, because a referenced table may come later. Without it, the
    //    tables were created in dependency order and only an FK whose target
    //    already exists (or is the table itself) goes inline; cycles stay in
    //    ALTER TABLE.
    FirstCreate := MaxInt;
    LastCreate := -1;
    for I := 0 to FForeignKeys.Count - 1 do
    begin
      Idx := -1;
      if DDL.SupportsInlineForeignKeys and
         (PtrInt(FForeignKeyTables.Objects[I]) = 1) then
        Idx := FCreateStatements.IndexOf(FForeignKeyTables[I]);
      if (Idx >= 0) and (OffSQL = '') then
      begin
        TargetIdx := FCreateStatements.IndexOf(FForeignKeyTargets[I]);
        if not (SameText(FForeignKeyTargets[I], FForeignKeyTables[I]) or
                (FDBTables.IndexOf(FForeignKeyTargets[I]) > -1) or
                ((TargetIdx >= 0) and (TargetIdx < Idx))) then
          Idx := -1;
      end;
      Prefix := 'ALTER TABLE ' + FForeignKeyTables[I] + ' ADD ';
      if (Idx < 0) or (Copy(FForeignKeys[I], 1, Length(Prefix)) <> Prefix) then
      begin
        Pending.AddObject(FForeignKeys[I], TObject(PtrInt(I)));
        Continue;
      end;
      J := PtrInt(FCreateStatements.Objects[Idx]);
      CreateSQL := FSQL[J];
      P := RPos(sLineBreak + ');', CreateSQL);
      if P = 0 then
        raise Exception.CreateFmt('%s: unexpected CREATE TABLE layout for %s',
          [FConnection.Dialect.Name, FForeignKeyTables[I]]);
      Insert(',' + sLineBreak + '  ' + Copy(FForeignKeys[I], Length(Prefix) + 1, MaxInt),
        CreateSQL, P);
      FSQL[J] := CreateSQL;
      if J < FirstCreate then
        FirstCreate := J;
      if J > LastCreate then
        LastCreate := J;
    end;
    if (LastCreate >= 0) and (OffSQL <> '') then
    begin
      FSQL.Insert(LastCreate + 1, DDL.ForeignKeyChecksSQL(True));
      FSQL.Insert(FirstCreate, OffSQL);
    end;

    // 2) Existing tables: ALTER TABLE, one per table when the dialect allows.
    if not DDL.MergeForeignKeysPerTable then
    begin
      FSQL.AddStrings(Pending);
      Exit;
    end;
    for I := 0 to Pending.Count - 1 do
      if Tables.IndexOf(FForeignKeyTables[PtrInt(Pending.Objects[I])]) < 0 then
        Tables.Add(FForeignKeyTables[PtrInt(Pending.Objects[I])]);
    for I := 0 to Tables.Count - 1 do
    begin
      Prefix := 'ALTER TABLE ' + Tables[I] + ' ADD ';
      Stmt := '';
      Clauses.Clear;
      for J := 0 to Pending.Count - 1 do
      begin
        if FForeignKeyTables[PtrInt(Pending.Objects[J])] <> Tables[I] then
          Continue;
        if Stmt = '' then
          Stmt := Pending[J];
        if Copy(Pending[J], 1, Length(Prefix)) = Prefix then
          Clauses.Add(Copy(Pending[J], Length(Prefix) + 1, MaxInt))
        else
          raise Exception.CreateFmt('%s: unexpected foreign key DDL for table %s: %s',
            [FConnection.Dialect.Name, Tables[I], Pending[J]]);
      end;
      if Clauses.Count > 1 then
        Stmt := DDL.MergeForeignKeyClauses(Tables[I], Clauses);
      FSQL.Add(Stmt);
    end;
  finally
    Clauses.Free;
    Tables.Free;
    Pending.Free;
  end;
end;

procedure TDeltaORMSchema.CreateIndexes;
var
  I, J: Integer;
  Obj: TDeltaModel;
  IdxList, ExistingNames: TStringList;
  DDL: IDeltaDDLDialect;
  Intro: IDeltaSchemaIntrospector;
begin
  DDL := FConnection.Dialect.DDL;
  Intro := FConnection.Dialect.Introspector;
  IdxList := TStringList.Create;
  ExistingNames := TStringList.Create;
  try
    for I := 0 to Pred(FModels.Count) do
    begin
      Obj := FModels.Items[I];
      if FDBTables.IndexOf(Obj.TableName) > -1 then
        Intro.GetIndexNames(FConnection, Obj.TableName, ExistingNames)
      else
        ExistingNames.Clear;

      TDDLBuilder.GetIndexes(Obj, DDL, IdxList, ExistingNames);
    end;

    for J := 0 to Pred(IdxList.Count) do
      if not IdxList[J].IsEmpty then
        FSQL.Add(IdxList[J]);
  finally
    ExistingNames.Free;
    IdxList.Free;
  end;
end;

procedure TDeltaORMSchema.EnsureMigrationTable;
var
  VersionType: string;
  RS: IDeltaResultSet;
  HasName, HasChecksum: Boolean;
  I: Integer;
begin
  if FDBTables.IndexOf(MIGRATION_TABLE) = -1 then
  begin
    VersionType := FConnection.Dialect.DDL.MigrationVersionColumnType;
    FSQL.Insert(0,
      'CREATE TABLE ' + MIGRATION_TABLE + ' (' +
      'version ' + VersionType + ' NOT NULL PRIMARY KEY, ' +
      'migration_name VARCHAR(255) NOT NULL, ' +
      'checksum VARCHAR(64) NOT NULL, ' +
      'applied_at ' + FConnection.Dialect.DDL.MigrationTimestampColumnType + ' NOT NULL)');
    Exit;
  end;

  HasName := False;
  HasChecksum := False;
  RS := FConnection.ExecuteQuery('SELECT * FROM ' + MIGRATION_TABLE + ' WHERE 1 = 0');
  try
    for I := 0 to RS.FieldCount - 1 do
    begin
      if SameText(RS.FieldName(I), 'migration_name') then
        HasName := True
      else if SameText(RS.FieldName(I), 'checksum') then
        HasChecksum := True;
    end;
  finally
    RS.Close;
  end;

  if not HasName then
    FSQL.Insert(0, 'ALTER TABLE ' + MIGRATION_TABLE + ' ADD migration_name VARCHAR(255)');
  if not HasChecksum then
    FSQL.Insert(0, 'ALTER TABLE ' + MIGRATION_TABLE + ' ADD checksum VARCHAR(64)');
end;

function TDeltaORMSchema.ReadDatabaseVersion: Int64;
var
  Val: Variant;
begin
  Result := 0;
  Val := FConnection.ExecuteScalar('SELECT MAX(version) AS version FROM ' + MIGRATION_TABLE);
  if not (VarIsNull(Val) or VarIsEmpty(Val)) then
    Result := Int64(Val);
end;

function TDeltaORMSchema.MigrationChecksum(ACount: Integer): string;
var
  I, J: Integer;
  C: Byte;
  HashA, HashB: QWord;
  S: string;
begin
  HashA := 2166136261;
  HashB := 5381;
  for I := 0 to ACount - 1 do
  begin
    S := FSQL[I] + #10;
    for J := 1 to Length(S) do
    begin
      C := Ord(S[J]);
      HashA := ((HashA and $FFFFFFFF) xor C) * 16777619;
      HashA := HashA and $FFFFFFFF;
      HashB := ((HashB and $FFFFFFFF) * 33) xor C;
      HashB := HashB and $FFFFFFFF;
    end;
  end;
  Result := IntToHex(Int64(HashA), 8) + IntToHex(Int64(HashB), 8);
end;

procedure TDeltaORMSchema.RegisterModel(Model: TDeltaModel);
begin
  FModels.Add(Model);
end;

procedure TDeltaORMSchema.RegisterModel(ModelClass: TDeltaModelClass);
begin
  RegisterModel(ModelClass.Create);
end;

procedure TDeltaORMSchema.PrepareDB(Persist: Boolean);
var
  I: Integer;
  S: string;
  HasMigration: Boolean;
  ModelDDLCount, InfrastructureDDLCount: Integer;
  Checksum, MigrationName, Secondary: string;
  DDL: IDeltaDDLDialect;
begin
  DDL := FConnection.Dialect.DDL;

  FSQL.Clear;
  FConstraints.Clear;
  FForeignKeys.Clear;
  FForeignKeyTables.Clear;
  FForeignKeyTargets.Clear;
  FExistingFKs.Clear;
  FExistingFKsLoaded := False;
  FCreateStatements.Clear;
  FDBTables.Clear;
  FConnection.GetTableNames(FDBTables);
  FServerInfo := FConnection.Dialect.Introspector.DetectServerInfo(FConnection);

  CreateTables;
  AlterTables;
  CreateConstraints;
  CreateIndexes;
  CreateForeignKeys;
  AppendForeignKeyStatements;

  ModelDDLCount := FSQL.Count;
  Checksum := MigrationChecksum(ModelDDLCount);
  HasMigration := FDBTables.IndexOf(MIGRATION_TABLE) = -1;
  EnsureMigrationTable;
  InfrastructureDDLCount := FSQL.Count - ModelDDLCount;

  if Persist and (FSQL.Count > 0) then
  begin
    FForeignKeyChecksOff := False;
    try
      for I := 0 to Pred(FSQL.Count) do
      begin
        S := FSQL.Strings[I];
        if S.Trim.IsEmpty then
          Continue;
        FConnection.ExecuteDirect(S);
        if S = DDL.ForeignKeyChecksSQL(False) then
          FForeignKeyChecksOff := True
        else if S = DDL.ForeignKeyChecksSQL(True) then
          FForeignKeyChecksOff := False;
        if DDL.RequiresCommitAfterInfraDDL and
           (I = InfrastructureDDLCount - 1) and
           FConnection.TransactionActive then
          FConnection.Commit;
      end;

      if HasMigration then
        FDatabaseVersion := 0
      else
        FDatabaseVersion := ReadDatabaseVersion;

      if ModelDDLCount > 0 then
      begin
        Inc(FDatabaseVersion);
        MigrationName := Format('preparedb_%6.6d', [FDatabaseVersion]);
        FConnection.ExecuteDirect(
          'INSERT INTO ' + MIGRATION_TABLE +
          ' (version, migration_name, checksum, applied_at) VALUES (' +
          IntToStr(FDatabaseVersion) + ', ' + QuotedStr(MigrationName) + ', ' +
          QuotedStr(Checksum) + ', CURRENT_TIMESTAMP)');
      end;

      if FConnection.TransactionActive then
        FConnection.Commit;

      FDBTables.Clear;
      FConnection.GetTableNames(FDBTables);
    except
      on E: Exception do
      begin
        // Roll back and restore FK validation as independent attempts: a
        // failure in one must not skip the other, nor replace the original
        // error. Every secondary failure is appended to the original message
        // and the original exception object (and class) is re-raised.
        Secondary := '';
        try
          if FConnection.TransactionActive then
            FConnection.Rollback;
        except
          on R: Exception do
            Secondary := Secondary + ' | additionally, rollback failed: ' +
              R.ClassName + ': ' + R.Message;
        end;
        if FForeignKeyChecksOff then
        begin
          FForeignKeyChecksOff := False;
          try
            FConnection.ExecuteDirect(DDL.ForeignKeyChecksSQL(True));
          except
            on R: Exception do
              Secondary := Secondary + ' | additionally, restoring ' +
                'FOREIGN_KEY_CHECKS failed: ' + R.ClassName + ': ' + R.Message;
          end;
        end;
        if Secondary <> '' then
          E.Message := E.Message + Secondary;
        raise;
      end;
    end;
  end;

  if Persist and (FSQL.Count = 0) then
    FDatabaseVersion := ReadDatabaseVersion;
end;

end.
