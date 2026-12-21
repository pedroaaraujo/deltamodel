program test_migrations_integration;
{$mode ObjFPC}{$H+}
uses
  cthreads, cwstring, Classes, SysUtils, StrUtils, Variants, SQLDB,
  sqlite3conn, pqconnection, ibconnection, mysql57conn, mysql57dyn, mssqlconn, oracleconnection,
  DeltaModel, DeltaModel.Fields,
  DeltaModel.ORM.Types, DeltaModel.ORM.Interfaces, DeltaModel.ORM.Registry,
  DeltaModel.ORM.Dialects, DeltaModel.ORM.Driver.SQLDB, DatabaseURLParser, DeltaModel.ORM.Schema;

type
  TConnectorAccess = class(TSQLConnector)
    procedure ConfigureMariaDB;
  end;
  { Real connection whose Rollback fails on demand (simulates a dropped link). }
  TFailingRollbackConnection = class(TSQLDBConnection)
  public
    FailRollback: Boolean;
    procedure Rollback; override;
  end;
  TParent = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FCode: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property Code: TDFIntNull read FCode write FCode;
  end;
  TBadFK = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FRef: TDFStringNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property Ref: TDFStringNull read FRef write FRef;
  end;
  TChild = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FParentId: TDFIntNull;
    FOtherId: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property ParentId: TDFIntNull read FParentId write FParentId;
    property OtherId: TDFIntNull read FOtherId write FOtherId;
  end;
  { Chain of new tables, registered in reverse order (referencing first). }
  TNodeA = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FUp: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property Up: TDFIntNull read FUp write FUp;
  end;
  TNodeB = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FAId: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property AId: TDFIntNull read FAId write FAId;
  end;
  TNodeC = class(TDeltaModel)
  private
    FId: TDFIntRequired;
    FBId: TDFIntNull;
  public
    procedure AfterConstruction; override;
  published
    property Id: TDFIntRequired read FId write FId;
    property BId: TDFIntNull read FBId write FBId;
  end;
var
  Scenario: string;
  Checks: Integer;
  Conn: IDeltaConnection;
  FailConn: TFailingRollbackConnection;

procedure TFailingRollbackConnection.Rollback;
begin
  if FailRollback then
    raise Exception.Create('rollback boom');
  inherited Rollback;
end;

procedure TConnectorAccess.ConfigureMariaDB;
begin
  CheckProxy;
  TMySQL57Connection(Proxy).SkipLibraryVersionCheck := True;
end;

procedure Check(Condition: Boolean; const Msg: string);
begin
  if not Condition then raise Exception.Create(Scenario + ': ' + Msg);
  Inc(Checks);
  WriteLn('[PASS] ', Scenario, ': ', Msg);
end;

{ SQL Server rejects two cascading FKs between the same tables and Oracle has
  no ON UPDATE: those two use plain restrict semantics. }
function RefDelete: TForeignKeyEvent;
begin
  if SameText(Conn.Dialect.Name, 'MSSQL') or SameText(Conn.Dialect.Name, 'Oracle') then
    Result := fkNone
  else
    Result := fkRestrict;
end;

function RefUpdate: TForeignKeyEvent;
begin
  if SameText(Conn.Dialect.Name, 'MSSQL') or SameText(Conn.Dialect.Name, 'Oracle') then
    Result := fkNone
  else
    Result := fkCascade;
end;

procedure TParent.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_parent';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  Code.FieldName := 'code';
  Code.DBOptions := [dboUnique];
  if (Scenario = 'cycle') or (Scenario = 'inlinefail') or (Scenario = 'rbfail') then Code.ForeignKey.References(TChild, 'id', fkNone, fkNone);
end;

procedure TBadFK.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_bad';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  Ref.FieldName := 'ref';
  // Incompatible type: the server refuses this CREATE TABLE even with FK checks off.
  Ref.ForeignKey.References(TChild, 'id', fkNone, fkNone);
end;

procedure TChild.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_child';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  ParentId.FieldName := 'parent_id';
  ParentId.ForeignKey.References(TParent, 'code', RefDelete, RefUpdate);
  OtherId.FieldName := 'other_id';
  OtherId.ForeignKey.References(TParent, 'code', RefDelete, RefUpdate);
  if Scenario = 'indexed' then ParentId.IsIndexed := True;
end;

procedure TNodeA.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_a';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  Up.FieldName := 'up';
  // Self reference in a table created in this run.
  if Scenario = 'chain' then Up.ForeignKey.References(TNodeA, 'id', fkNone, fkNone);
end;

procedure TNodeB.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_b';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  AId.FieldName := 'a_id';
  AId.ForeignKey.References(TNodeA, 'id', fkNone, fkNone);
end;

procedure TNodeC.AfterConstruction;
begin
  inherited;
  TableName := 'dm_' + Scenario + '_c';
  Id.FieldName := 'id';
  Id.DBOptions := [dboPrimaryKey];
  BId.FieldName := 'b_id';
  BId.ForeignKey.References(TNodeB, 'id', fkNone, fkNone);
end;

function IsFKViolation(const Msg: string): Boolean;
begin
  // PostgreSQL, MySQL, Firebird and SQL Server say FOREIGN KEY; Oracle only
  // gives ORA-02291 (insert) or ORA-02298 (cannot validate an added FK).
  Result := (Pos('FOREIGN KEY', UpperCase(Msg)) > 0) or (Pos('ORA-02291', Msg) > 0) or
    (Pos('ORA-02298', Msg) > 0);
end;

{ Statements of the plan that start with 'ALTER TABLE <table> ADD' and create
  an FK: number of statements and number of FK clauses in them. }
procedure CountAlterFK(SQL: TStrings; const TableName: string;
  out Statements, Clauses: Integer);
var
  I, P: Integer;
  S: string;
begin
  Statements := 0;
  Clauses := 0;
  for I := 0 to SQL.Count - 1 do
  begin
    S := SQL[I];
    if (Pos('ALTER TABLE ' + TableName + ' ADD', S) <> 1) or (Pos('FOREIGN KEY', S) = 0) then
      Continue;
    Inc(Statements);
    P := Pos('FOREIGN KEY', S);
    while P > 0 do
    begin
      Inc(Clauses);
      P := PosEx('FOREIGN KEY', S, P + 1);
    end;
  end;
end;

{ Reads the bulk FK catalog of the dialect, as the planner does. }
function BulkCatalogHas(const ATable, AColumn, ARefTable, ARefColumn: string): Boolean;
var
  RS: IDeltaResultSet;
begin
  Result := False;
  RS := Conn.ExecuteQuery(Conn.Dialect.Introspector.AllForeignKeysSQL);
  try
    while RS.Next do
      if SameText(RS.AsString('source_table'), ATable) and
         SameText(RS.AsString('source_column'), AColumn) and
         SameText(RS.AsString('target_table'), ARefTable) and
         SameText(RS.AsString('target_column'), ARefColumn) and
         (RS.AsString('constraint_name') <> '') then
        Result := True;
  finally RS.Close; end;
  Conn.Commit;
end;

function InlineFKInCreate(SQL: TStrings; const TableName: string): Boolean;
var
  Text, Stmt: string;
  P: Integer;
begin
  Text := SQL.Text;
  P := Pos('CREATE TABLE IF NOT EXISTS ' + TableName + ' ', Text);
  if P = 0 then P := Pos('CREATE TABLE ' + TableName, Text);
  if P = 0 then Exit(False);
  Stmt := Copy(Text, P, MaxInt);
  P := Pos(';', Stmt);
  if P > 0 then Stmt := Copy(Stmt, 1, P);
  // SQLite writes the FK unnamed; the others use the canonical FK_ name.
  Result := (Pos('FOREIGN KEY', Stmt) > 0) and
    (SameText(Conn.Dialect.Name, 'SQLite') or (Pos('CONSTRAINT FK_', Stmt) > 0));
end;

procedure RunScenario(const Name: string);
var
  Schema: TDeltaORMSchema;
  ParentName, ChildName, Extra, Plan: string;
  Failed, IsSQLite, Merge, InlineNew, HasOff: Boolean;
  Stmts, Clauses: Integer;
  Version: Int64;
  RS: IDeltaResultSet;
begin
  Scenario := Name;
  IsSQLite := SameText(Conn.Dialect.Name, 'SQLite');
  Merge := Conn.Dialect.DDL.MergeForeignKeysPerTable;
  InlineNew := Conn.Dialect.DDL.SupportsInlineForeignKeys;
  HasOff := Conn.Dialect.DDL.ForeignKeyChecksSQL(True) <> '';
  WriteLn('SCENARIO ', Name);
  ParentName := 'dm_' + Name + '_parent';
  ChildName := 'dm_' + Name + '_child';
  if Name = 'alter' then
  begin
    Conn.ExecuteDirect('CREATE TABLE ' + ParentName + ' (id INTEGER NOT NULL PRIMARY KEY)');
    Conn.ExecuteDirect('CREATE TABLE ' + ChildName + ' (id INTEGER NOT NULL PRIMARY KEY)');
    Conn.Commit;
    Conn.ExecuteDirect('INSERT INTO ' + ParentName + ' (id) VALUES (7)');
    Conn.Commit;
  end;
  if (Name = 'inlinefail') or (Name = 'rbfail') then
  begin
    // Only the child exists, with an orphan row; the parent is new (inline FK).
    Conn.ExecuteDirect('CREATE TABLE ' + ChildName + ' (id INTEGER NOT NULL PRIMARY KEY, parent_id INTEGER, other_id INTEGER)');
    Conn.Commit;
    Conn.ExecuteDirect('INSERT INTO ' + ChildName + ' (id,parent_id) VALUES (1,999)');
    Conn.Commit;
  end;
  if (Name = 'existing') or (Name = 'legacy') or (Name = 'orphan') then
  begin
    Conn.ExecuteDirect('CREATE TABLE ' + ParentName + ' (id INTEGER NOT NULL PRIMARY KEY, code INTEGER UNIQUE)');
    Extra := '';
    if Name = 'legacy' then Extra := ', CONSTRAINT legacy_fk FOREIGN KEY (parent_id) REFERENCES ' + ParentName + '(code)';
    Conn.ExecuteDirect('CREATE TABLE ' + ChildName + ' (id INTEGER NOT NULL PRIMARY KEY, parent_id INTEGER, other_id INTEGER' + Extra + ')');
    Conn.Commit;
    if Name = 'orphan' then Conn.ExecuteDirect('INSERT INTO ' + ChildName + ' (id,parent_id) VALUES (1,999)');
    Conn.Commit;
  end;
  Schema := TDeltaORMSchema.Create(Conn);
  try
    try
      Schema.RegisterModel(TChild);
      Schema.RegisterModel(TParent);
      if (Name = 'inlinefail') or (Name = 'rbfail') then Schema.RegisterModel(TBadFK);
      if IsSQLite and ((Name = 'alter') or (Name = 'existing') or (Name = 'legacy') or (Name = 'orphan')) then
      begin
        Failed := False;
        try Schema.PrepareDB(True);
        except on E: Exception do Failed := Pos('requires rebuilding', E.Message) > 0; end;
        Check(Failed, 'unsupported FK alteration rejected before execution');
        if Name = 'alter' then
        begin
          RS := Conn.ExecuteQuery('SELECT * FROM ' + ParentName);
          try
            Check(RS.FieldCount = 1, 'planning failure left original structure intact');
            Check(RS.Next and (RS.AsInteger(0) = 7), 'planning failure preserved existing data');
          finally RS.Close; end;
        end;
        Exit;
      end;
      if (Name = 'inlinefail') or (Name = 'rbfail') then
      begin
        if not HasOff then Exit;
        Failed := False;
        try Schema.PrepareDB(True);
        except on E: Exception do begin
          Failed := True; WriteLn('Expected error: ', E.ClassName, ': ', E.Message);
          if Name = 'rbfail' then
          begin
            Check(Pos('rollback boom', E.Message) > 0, 'rollback failure is reported in the message');
            // MariaDB reports errno 150; MySQL 8 names the incompatible columns.
            Check((Pos('errno: 150', E.Message) > 0) or (Pos('incompatible', E.Message) > 0),
              'original error is preserved');
            Check(E.ClassName <> 'Exception', 'original exception class is preserved');
          end;
        end; end;
        Check(Failed, 'a CREATE TABLE inside the FK-off window fails');
        Check(Integer(Conn.ExecuteScalar('SELECT @@foreign_key_checks')) = 1,
          'FK validation is on after a failure past an inline FK');
        if Name = 'rbfail' then begin FailConn.FailRollback := False; Conn.Rollback; end;
        Exit;
      end;
      if Name = 'orphan' then
      begin
        Version := Conn.ExecuteScalar('SELECT MAX(version) FROM deltamodel_schema_migrations');
        Failed := False;
        try Schema.PrepareDB(True);
        except on E: Exception do begin Failed := IsFKViolation(E.Message); WriteLn('Expected FK error: ', E.Message); end; end;
        Check(Failed, 'orphan data prevents FK creation');
        Check(Int64(Conn.ExecuteScalar('SELECT MAX(version) FROM deltamodel_schema_migrations')) = Version, 'failed migration does not record success');
        if HasOff then
          Check(Integer(Conn.ExecuteScalar('SELECT @@foreign_key_checks')) = 1,
            'FK validation is on after a failed PrepareDB');
        Exit;
      end;
      Schema.PrepareDB(False);
      Plan := Schema.SQL.Text;
      if not IsSQLite then
      begin
        Check(Pos('FOREIGN KEY', Plan) > 0, 'pending FKs included in plan');
        if Name = 'alter' then
          Check(Pos('ALTER TABLE ' + ParentName + ' ADD ', Plan) < Pos('FOREIGN KEY', Plan), 'new target column precedes FK');
        if Name = 'legacy' then
          Check(Pos('FOREIGN KEY (parent_id)', Plan) = 0, 'legacy FK not duplicated');
        // Child FKs target parent.code (UNIQUE, not the PK): they stay in
        // ALTER TABLE, after the index that makes them valid; one statement
        // per table when the dialect merges them.
        if (Name = 'fresh') or (Name = 'indexed') or (Name = 'existing') then
        begin
          CountAlterFK(Schema.SQL, ChildName, Stmts, Clauses);
          Check(Clauses = 2, 'FKs to a non-PK column stay in ALTER TABLE');
          if Merge then
            Check(Stmts = 1, 'FKs of one table merged in one ALTER TABLE')
          else
            Check(Stmts = 2, 'FKs of one table stay in one ALTER TABLE each');
        end;
        // In 'cycle', parent.code targets child.id (the PK), child is created first.
        if Name = 'cycle' then
        begin
          CountAlterFK(Schema.SQL, ParentName, Stmts, Clauses);
          if InlineNew then
          begin
            Check(Clauses = 0, 'FK of a new table to a PK is not in ALTER TABLE');
            Check(InlineFKInCreate(Schema.SQL, ParentName),
              'CREATE TABLE of the parent contains CONSTRAINT FK_');
            Check(Pos(ChildName + ' ', Plan) < Pos(ParentName + ' ', Plan),
              'referenced table is created before the table that references it');
          end
          else
            Check(Clauses = 1, 'dialect without inline FK keeps the FK in ALTER TABLE');
        end;
      end;
      Schema.PrepareDB(True);
      Check(Schema.DatabaseVersion > 0, 'migration recorded after successful DDL');
      if HasOff then
        Check(Integer(Conn.ExecuteScalar('SELECT @@foreign_key_checks')) = 1,
          'FK validation is on again after PrepareDB');
      Conn.Commit;
      if Name <> 'cycle' then
      begin
        Check(BulkCatalogHas(ChildName, 'parent_id', ParentName, 'code'),
          'bulk FK catalog lists the FK parent_id');
        Check(BulkCatalogHas(ChildName, 'other_id', ParentName, 'code'),
          'bulk FK catalog lists the FK other_id');
      end;
      if Name = 'cycle' then
      begin
        Check(BulkCatalogHas(ParentName, 'code', ChildName, 'id'), 'bulk FK catalog lists the inline FK');
        Check(Conn.Dialect.Introspector.ForeignKeyExists(Conn, ParentName, 'code', ChildName, 'id'),
          'per-table FK catalog lists the inline FK');
        if IsSQLite then
          Check(Integer(Conn.ExecuteScalar('PRAGMA foreign_keys')) = 1,
            'SQLite enforces foreign keys in the cycle scenario');
        Failed := False;
        try
          Conn.ExecuteDirect('INSERT INTO ' + ParentName + ' (id,code) VALUES (1,999)');
          Conn.Commit;
          // Not rejected: remove the dirty row before the Check fails.
          Conn.ExecuteDirect('DELETE FROM ' + ParentName + ' WHERE id = 1');
          Conn.Commit;
        except
          on E: Exception do begin
            Failed := IsFKViolation(E.Message);
            if Conn.TransactionActive then Conn.Rollback;
            WriteLn('Expected FK error: ', E.Message);
          end;
        end;
        Check(Failed, 'database rejects orphan inline FK value');
      end;
      if Name <> 'cycle' then
      begin
        Conn.ExecuteDirect('INSERT INTO ' + ParentName + ' (id,code) VALUES (1,100)');
        Conn.ExecuteDirect('INSERT INTO ' + ChildName + ' (id,parent_id,other_id) VALUES (1,100,100)');
        Conn.Commit;
        Failed := False;
        try
          Conn.ExecuteDirect('INSERT INTO ' + ChildName + ' (id,parent_id,other_id) VALUES (2,999,100)');
          Conn.Commit;
        except
          on E: Exception do begin
            Failed := IsFKViolation(E.Message);
            if Conn.TransactionActive then Conn.Rollback;
            WriteLn('Expected FK error: ', E.Message);
          end;
        end;
        Check(Failed, 'database rejects orphan FK value');
        Check(Int64(Conn.ExecuteScalar('SELECT COUNT(*) FROM ' + ChildName)) = 1, 'valid row preserved after rejected insert');
      end;
      Version := Schema.DatabaseVersion;
      Schema.PrepareDB(True);
      Check(Schema.SQL.Count = 0, 'second execution has no DDL');
      Check(Schema.DatabaseVersion = Version, 'second execution adds no history');
    except
      on E: Exception do begin
        WriteLn('Generated plan:', LineEnding, Schema.SQL.Text);
        raise;
      end;
    end;
  finally
    Schema.Free;
  end;
end;

procedure RunNodeScenario(const Name: string);
var
  Schema: TDeltaORMSchema;
  A, B, C, Plan: string;
  InlineNew, IsSQLite, Failed, HasOff: Boolean;
  Stmts, Clauses, StmtsB, ClausesB: Integer;
  Version: Int64;
begin
  Scenario := Name;
  IsSQLite := SameText(Conn.Dialect.Name, 'SQLite');
  InlineNew := Conn.Dialect.DDL.SupportsInlineForeignKeys;
  HasOff := Conn.Dialect.DDL.ForeignKeyChecksSQL(True) <> '';
  WriteLn('SCENARIO ', Name);
  A := 'dm_' + Name + '_a';
  B := 'dm_' + Name + '_b';
  C := 'dm_' + Name + '_c';
  if Name = 'extarget' then
  begin
    // The referenced table already exists: the FK of the new table is inline.
    Conn.ExecuteDirect('CREATE TABLE ' + A + ' (id INTEGER NOT NULL PRIMARY KEY, up INTEGER)');
    Conn.Commit;
  end;
  Schema := TDeltaORMSchema.Create(Conn);
  try
    try
      // Referencing tables first: the planner must order the CREATE TABLEs.
      Schema.RegisterModel(TNodeC);
      Schema.RegisterModel(TNodeB);
      Schema.RegisterModel(TNodeA);
      Schema.PrepareDB(False);
      Plan := Schema.SQL.Text;
      CountAlterFK(Schema.SQL, C, Stmts, Clauses);
      CountAlterFK(Schema.SQL, B, StmtsB, ClausesB);
      if InlineNew or IsSQLite then
      begin
        Check((Clauses = 0) and (ClausesB = 0), 'FKs to the PK of a table created before are not in ALTER TABLE');
        Check(Pos('ADD CONSTRAINT FK_', Plan) = 0, 'the plan has no ALTER TABLE ... ADD CONSTRAINT FK_');
        Check(InlineFKInCreate(Schema.SQL, C) and InlineFKInCreate(Schema.SQL, B),
          'FKs are inside the CREATE TABLE');
        if (not IsSQLite) and (Name = 'chain') and (not HasOff) then
        begin
          Check((Pos(A + ' ', Plan) < Pos(B + ' ', Plan)) and (Pos(B + ' ', Plan) < Pos(C + ' ', Plan)),
            'CREATE TABLEs are in dependency order');
        end;
        if (not IsSQLite) and (Name = 'chain') then
          Check(InlineFKInCreate(Schema.SQL, A), 'self reference is inside the CREATE TABLE');
      end
      else
        Check((Clauses = 1) and (ClausesB = 1), 'dialect without inline FK uses ALTER TABLE');
      Schema.PrepareDB(True);
      Check(Schema.DatabaseVersion > 0, 'migration recorded');
      if HasOff then
        Check(Integer(Conn.ExecuteScalar('SELECT @@foreign_key_checks')) = 1,
          'FK validation is on again after PrepareDB');
      Check(BulkCatalogHas(B, 'a_id', A, 'id'), 'bulk FK catalog lists b.a_id');
      Check(BulkCatalogHas(C, 'b_id', B, 'id'), 'bulk FK catalog lists c.b_id');
      if Name = 'chain' then
        Check(BulkCatalogHas(A, 'up', A, 'id'), 'bulk FK catalog lists the self reference');
      Check(Conn.Dialect.Introspector.ForeignKeyExists(Conn, C, 'b_id', B, 'id'), 'per-table FK catalog lists c.b_id');
      Conn.Commit;
      Conn.ExecuteDirect('INSERT INTO ' + A + ' (id) VALUES (1)');
      Conn.ExecuteDirect('INSERT INTO ' + B + ' (id,a_id) VALUES (1,1)');
      Conn.ExecuteDirect('INSERT INTO ' + C + ' (id,b_id) VALUES (1,1)');
      Conn.Commit;
      Failed := False;
      try
        Conn.ExecuteDirect('INSERT INTO ' + C + ' (id,b_id) VALUES (2,999)');
        Conn.Commit;
      except
        on E: Exception do begin
          Failed := IsFKViolation(E.Message);
          if Conn.TransactionActive then Conn.Rollback;
          WriteLn('Expected FK error: ', E.Message);
        end;
      end;
      Check(Failed, 'database rejects an orphan value in the inline FK');
      Failed := False;
      try
        Conn.ExecuteDirect('INSERT INTO ' + B + ' (id,a_id) VALUES (2,999)');
        Conn.Commit;
      except
        on E: Exception do begin
          Failed := IsFKViolation(E.Message);
          if Conn.TransactionActive then Conn.Rollback;
          WriteLn('Expected FK error: ', E.Message);
        end;
      end;
      Check(Failed, 'database rejects an orphan value in the second inline FK');
      Version := Schema.DatabaseVersion;
      Schema.PrepareDB(True);
      Check(Schema.SQL.Count = 0, 'second execution has no DDL');
      Check(Schema.DatabaseVersion = Version, 'second execution adds no history');
    except
      on E: Exception do begin
        WriteLn('Generated plan:', LineEnding, Schema.SQL.Text);
        raise;
      end;
    end;
  finally
    Schema.Free;
  end;
end;

var
  URL, VersionSQL: string;
  Attempts, Waits: Integer;
  SQLDBAccess: ISQLDBConnectionAccess;
  Cfg: TDatabaseConfig;
begin
  try
    URL := GetEnvironmentVariable('DELTAMODEL_TEST_URL');
    if URL = '' then raise Exception.Create('DELTAMODEL_TEST_URL must point to a disposable test database');
    if Pos('mysql:', URL) = 1 then mysql57dyn.InitialiseMysql('libmariadb.so.3');
    Conn := TDeltaORM.CreateConnection(URL);
    try
      if Supports(Conn, ISQLDBConnectionAccess, SQLDBAccess) then
      begin
        if SameText(Conn.Dialect.Name, 'SQLite') then
          SQLDBAccess.Connector.Params.Values['foreign_keys'] := 'ON';
        if SameText(Conn.Dialect.Name, 'MySQL') then
          TConnectorAccess(SQLDBAccess.Connector).ConfigureMariaDB;
      end;
      Waits := StrToIntDef(GetEnvironmentVariable('DELTAMODEL_TEST_WAIT'), 30) * 2;
      for Attempts := 1 to Waits do
      begin
        try Conn.Connect; Break;
        except if Attempts = Waits then raise; Sleep(500); end;
      end;
      if SameText(Conn.Dialect.Name, 'SQLite') then
        VersionSQL := 'SELECT sqlite_version()'
      else if SameText(Conn.Dialect.Name, 'MSSQL') then
        VersionSQL := 'SELECT @@VERSION'
      else if SameText(Conn.Dialect.Name, 'Oracle') then
        VersionSQL := 'SELECT banner FROM v$version WHERE ROWNUM = 1'
      else if SameText(Conn.Dialect.Name, 'Firebird') then
        VersionSQL := 'SELECT rdb$get_context(''SYSTEM'',''ENGINE_VERSION'') FROM rdb$database'
      else
        VersionSQL := 'SELECT version()';
      // DB-Library (FreeTDS dblib) opens sessions with ANSI_NULL_DFLT_ON off,
      // so a column without NULL/NOT NULL becomes NOT NULL.
      if SameText(Conn.Dialect.Name, 'MSSQL') then
        Conn.ExecuteDirect('SET ANSI_NULL_DFLT_ON ON');
      WriteLn('SERVER ', VarToStr(Conn.ExecuteScalar(VersionSQL)));
      Conn.Commit;
      RunScenario('fresh');
      RunScenario('alter');
      RunScenario('existing');
      RunScenario('legacy');
      RunScenario('cycle');
      RunScenario('indexed');
      RunScenario('orphan');
      RunScenario('inlinefail');
      RunNodeScenario('chain');
      RunNodeScenario('extarget');
      if SameText(Conn.Dialect.Name, 'MySQL') then
      begin
        // Same database, new session whose Rollback fails: the FK restore
        // must still run and the original error must survive.
        Cfg := ParseDatabaseURL(URL);
        try FailConn := TFailingRollbackConnection.Create(Cfg, Conn.Dialect);
        finally Cfg.Params.Free; end;
        Conn := FailConn;
        TConnectorAccess(FailConn.Connector).ConfigureMariaDB;
        Conn.Connect;
        FailConn.FailRollback := True;
        RunScenario('rbfail');
      end;
      WriteLn('RESULT: ', Checks, ' integration checks passed');
    finally Conn := nil; end;
  except
    on E: Exception do begin WriteLn('[FAIL] ', E.ClassName, ': ', E.Message); Halt(1); end;
  end;
end.
