program bench_preparedb;
{ Times TDeltaORMSchema.PrepareDB on 80 models chained by FK to the PK, in an
  empty database and again in the prepared one. The target database is
  DELTAMODEL_TEST_URL and must be disposable: the bench_* tables are dropped
  first. Set DELTAMODEL_PROFILE=1 for the per-phase profile. The same source
  builds against an older DeltaModel tree for the "before" figures. }
{$mode ObjFPC}{$H+}
uses
  cthreads, cwstring, Classes, SysUtils, StrUtils, Variants, SQLDB,
  sqlite3conn, pqconnection, ibconnection, mysql57conn, mysql57dyn, mssqlconn, oracleconnection,
  DeltaModel, DeltaModel.Fields,
  DeltaModel.ORM.Types, DeltaModel.ORM.Interfaces, DeltaModel.ORM.Registry,
  DeltaModel.ORM.Dialects, DeltaModel.ORM.Driver.SQLDB, DatabaseURLParser, DeltaModel.ORM.Schema, DeltaModel.ORM.Profile;

{$I bench_preparedb_types.inc}

type
  TConnectorAccess = class(TSQLConnector)
    procedure ConfigureMariaDB;
  end;

procedure TConnectorAccess.ConfigureMariaDB;
begin
  CheckProxy;
  TMySQL57Connection(Proxy).SkipLibraryVersionCheck := True;
end;

procedure RegisterBenchModels(ASchema: TDeltaORMSchema); forward;

{$I bench_preparedb_impl.inc}

var
  Conn: IDeltaConnection;

procedure DropBenchTables;
var
  Tables: TStringList;
  I, N: Integer;
begin
  Tables := TStringList.Create;
  try
    Conn.GetTableNames(Tables);
    // Highest first: n(i) references n(i-1).
    for N := 80 downto 1 do
      for I := 0 to Tables.Count - 1 do
        if SameText(Tables[I], Format('bench_n%.2d', [N])) then
        begin
          Conn.ExecuteDirect('DROP TABLE ' + Tables[I]);
          Conn.Commit;
        end;
    for I := 0 to Tables.Count - 1 do
      if SameText(Tables[I], 'deltamodel_schema_migrations') then
      begin
        Conn.ExecuteDirect('DROP TABLE ' + Tables[I]);
        Conn.Commit;
      end;
  finally
    Tables.Free;
  end;
end;

procedure RunPhase(const Phase: string);
var
  Schema: TDeltaORMSchema;
  T0: QWord;
  I, Total, AlterFK, InlineFK: Integer;
  Report: TStringList;
begin
  ProfileReset;
  Schema := TDeltaORMSchema.Create(Conn);
  try
    RegisterBenchModels(Schema);
    T0 := GetTickCount64;
    Schema.PrepareDB(True);
    T0 := GetTickCount64 - T0;
    Total := Schema.SQL.Count;
    AlterFK := 0;
    InlineFK := 0;
    for I := 0 to Total - 1 do
    begin
      if (Pos('ALTER TABLE', Schema.SQL[I]) = 1) and (Pos('FOREIGN KEY', Schema.SQL[I]) > 0) then
        Inc(AlterFK);
      if (Pos('CREATE TABLE', Schema.SQL[I]) = 1) and (Pos('FOREIGN KEY', Schema.SQL[I]) > 0) then
        Inc(InlineFK);
    end;
    WriteLn('RESULT backend=', Conn.Dialect.Name, ' phase=', Phase, ' ms=', T0,
      ' statements=', Total, ' alter_fk=', AlterFK, ' create_with_fk=', InlineFK);
    if ProfileEnabled then
    begin
      Report := TStringList.Create;
      try
        ProfileReport(Report, 8);
        WriteLn('PROFILE phase=', Phase, LineEnding, Report.Text);
      finally
        Report.Free;
      end;
    end;
  finally
    Schema.Free;
  end;
end;

var
  URL: string;
  Attempts, Waits: Integer;
  SQLDBAccess: ISQLDBConnectionAccess;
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
      DropBenchTables;
      RunPhase('empty');
      RunPhase('prepared');
    finally Conn := nil; end;
  except
    on E: Exception do begin WriteLn('[FAIL] ', E.ClassName, ': ', E.Message); Halt(1); end;
  end;
end.
