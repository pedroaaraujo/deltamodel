program test_currency_mariadb;
{$mode objfpc}{$H+}

{ Verificacao em MariaDB real: a coluna gerada para TDFCurrency continua
  DECIMAL(18,4) e a ida e volta preserva a escala. URL via argumento:
  mysql80://usuario:senha@host:porta/banco }

uses
  SysUtils, Classes, Variants, mysql80conn,
  DeltaModel, DeltaModel.Fields, DeltaModel.ORM.DDL,
  DeltaModel.ORM.Interfaces, DeltaModel.ORM.Types,
  DeltaModel.ORM.Registry, DeltaModel.ORM.Dialects, DeltaModel.ORM.Driver.SQLDB;

type
  TItemMoeda = class(TDeltaModel)
  private
    FId: TDFInt64Null;
    FValor: TDFCurrencyRequired;
  published
    property id: TDFInt64Null read FId write FId;
    property valor: TDFCurrencyRequired read FValor write FValor;
  public
    procedure AfterConstruction; override;
  end;

procedure TItemMoeda.AfterConstruction;
begin
  inherited;
  TableName := 'cur_maria';
  id.FieldName := 'id';
  id.DBOptions := [dboPrimaryKey];
  valor.FieldName := 'valor';
end;

var
  Fails: Integer = 0;
  Conn: IDeltaConnection;

procedure Check(AOk: Boolean; const AMsg: string);
begin
  if AOk then
    WriteLn('[OK] ', AMsg)
  else
  begin
    WriteLn('[FAIL] ', AMsg);
    Inc(Fails);
  end;
end;

function Escalar(const ASQL: string): string;
begin
  Result := VarToStr(Conn.ExecuteScalar(ASQL));
end;

procedure Gravar(AId: Int64; const ATexto: string);
var
  St: IDeltaStatement;
begin
  St := Conn.CreateStatement('INSERT INTO cur_maria (id, valor) VALUES (:id, :valor)');
  St.Params.SetParam('id', AId);
  St.Params.SetParam('valor', StrToCurr(ATexto));
  St.Execute;
end;

var
  Item: TItemMoeda;
  Extra: TStringList;
  DDL: string;
  Url: string;
begin
  if ParamCount < 1 then
  begin
    WriteLn('Uso: test_currency_mariadb mysql80://usuario:senha@host:porta/banco');
    Halt(2);
  end;
  Url := ParamStr(1);

  Item := TItemMoeda.Create;
  Extra := TStringList.Create;
  try
    DDL := TDDLBuilder.CreateTableAndFields(Item, Extra, 'mysql', False, 0);
    Check(Pos('DECIMAL(18,4)', DDL) > 0, 'DDL MySQL/MariaDB gera DECIMAL(18,4) para TDFCurrency');
    WriteLn('DDL: ', DDL);
  finally
    Extra.Free;
    Item.Free;
  end;

  Conn := TDeltaORM.Connect(Url);
  Conn.ExecuteDirect('DROP TABLE IF EXISTS cur_maria');
  Conn.ExecuteDirect(DDL);

  Check(Escalar('SELECT NUMERIC_PRECISION FROM information_schema.COLUMNS ' +
    'WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = ''cur_maria'' AND COLUMN_NAME = ''valor''') = '18',
    'coluna criada no MariaDB com precisao 18');
  Check(Escalar('SELECT NUMERIC_SCALE FROM information_schema.COLUMNS ' +
    'WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = ''cur_maria'' AND COLUMN_NAME = ''valor''') = '4',
    'coluna criada no MariaDB com escala 4');

  Gravar(1, '1234.5678');
  Gravar(2, '123456789012.3456');
  Check(Escalar('SELECT CAST(valor AS CHAR) FROM cur_maria WHERE id = 1') = '1234.5678',
    'MariaDB devolve 1234.5678 sem perda');
  Check(Escalar('SELECT CAST(valor AS CHAR) FROM cur_maria WHERE id = 2') = '123456789012.3456',
    'MariaDB devolve 16 digitos sem perda');

  Conn.ExecuteDirect('DROP TABLE IF EXISTS cur_maria');

  if Fails = 0 then WriteLn('OK') else WriteLn('FALHAS: ', Fails);
  Halt(Fails);
end.
