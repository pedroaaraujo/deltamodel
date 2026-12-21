program test_migrations_integration;
{$mode ObjFPC}{$H+}
uses
  cthreads, cwstring, Classes, SysUtils, StrUtils, Variants, SQLDB,
  sqlite3conn, pqconnection, ibconnection, mysql57conn, mysql57dyn,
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
  ParentId.ForeignKey.References(TParent, 'code');
  OtherId.FieldName := 'other_id';
  OtherId.ForeignKey.References(TParent, 'code');
  if Scenario = 'indexed' then ParentId.IsIndexed := True;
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
  Result := Pos('CONSTRAINT FK_', Stmt) > 0;
end;

procedure RunScenario(const Name: string);
var
  Schema: TDeltaORMSchema;
  ParentName, ChildName, Extra, Plan: string;
  Failed, IsSQLite: Boolean;
  Version: Int64;
  RS: IDeltaResultSet;
begin
  Scenario := Name;
  IsSQLite := SameText(Conn.Dialect.Name, 'SQLite');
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
        if IsSQLite then Exit;
        Failed := False;
        try Schema.PrepareDB(True);
        except on E: Exception do begin
          Failed := True; WriteLn('Expected error: ', E.ClassName, ': ', E.Message);
          if Name = 'rbfail' then
          begin
            Check(Pos('rollback boom', E.Message) > 0, 'rollback failure is reported in the message');
            Check(Pos('errno: 150', E.Message) > 0, 'original error is preserved');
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
        except on E: Exception do begin Failed := Pos('FOREIGN KEY', UpperCase(E.Message)) > 0; WriteLn('Expected FK error: ', E.Message); end; end;
        Check(Failed, 'orphan data prevents FK creation');
        Check(Int64(Conn.ExecuteScalar('SELECT MAX(version) FROM deltamodel_schema_migrations')) = Version, 'failed migration does not record success');
        if Conn.Dialect.DDL.ForeignKeyChecksSQL(True) <> '' then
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
        if Conn.Dialect.DDL.MergeForeignKeysPerTable then
        begin
          // Child FKs target parent.code (UNIQUE, not the PK): they must stay
          // in ALTER TABLE, after the index that makes them valid.
          if (Name = 'fresh') or (Name = 'indexed') then
            Check(Pos('ALTER TABLE ' + ChildName + ' ADD CONSTRAINT', Plan) > 0,
              'FK to a non-PK column stays in ALTER TABLE');
          // In 'cycle', parent.code targets child.id (the PK): inline.
          if Name = 'cycle' then
          begin
            Check(Pos('ALTER TABLE ' + ParentName + ' ADD CONSTRAINT FK_', Plan) = 0,
              'FK of a new table to a PK is not in ALTER TABLE');
            Check(InlineFKInCreate(Schema.SQL, ParentName),
              'CREATE TABLE of the parent contains CONSTRAINT FK_');
          end;
          if Name = 'existing' then
            Check(Pos('ALTER TABLE ' + ChildName + ' ADD CONSTRAINT', Plan) =
              RPos('ALTER TABLE ' + ChildName + ' ADD CONSTRAINT', Plan),
              'FKs of an existing table merged in one ALTER TABLE');
        end;
      end;
      Schema.PrepareDB(True);
      Check(Schema.DatabaseVersion > 0, 'migration recorded after successful DDL');
      if Conn.Dialect.DDL.ForeignKeyChecksSQL(True) <> '' then
        Check(Integer(Conn.ExecuteScalar('SELECT @@foreign_key_checks')) = 1,
          'FK validation is on again after PrepareDB');
      if Name = 'cycle' then
      begin
        if Conn.Dialect.DDL.ForeignKeyChecksSQL(True) <> '' then
          Check(Int64(Conn.ExecuteScalar(
            'SELECT COUNT(*) FROM information_schema.REFERENTIAL_CONSTRAINTS ' +
            'WHERE CONSTRAINT_SCHEMA = DATABASE() AND TABLE_NAME = ''' + ParentName + '''')) = 1,
            'inline FK exists in the catalog');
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
            Failed := Pos('FOREIGN KEY', UpperCase(E.Message)) > 0;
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
            Failed := Pos('FOREIGN KEY', UpperCase(E.Message)) > 0;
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

var
  URL, VersionSQL: string;
  Attempts: Integer;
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
      for Attempts := 1 to 60 do
      begin
        try Conn.Connect; Break;
        except if Attempts = 60 then raise; Sleep(500); end;
      end;
      if SameText(Conn.Dialect.Name, 'SQLite') then
        VersionSQL := 'SELECT sqlite_version()'
      else if SameText(Conn.Dialect.Name, 'Firebird') then
        VersionSQL := 'SELECT rdb$get_context(''SYSTEM'',''ENGINE_VERSION'') FROM rdb$database'
      else
        VersionSQL := 'SELECT version()';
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
