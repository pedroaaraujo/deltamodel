program test_currency_roundtrip;
{$mode objfpc}{$H+}

{ Ida e volta de TDFCurrency (escala 4, DECIMAL(18,4) / TEXT no SQLite) com
  conexao SQLite real. Falha se o binding perder casas decimais. }

uses
  SysUtils, Variants, sqlite3conn,
  DeltaModel.Fields, DeltaModel.ORM.Interfaces, DeltaModel.ORM.Types,
  DeltaModel.ORM.Registry, DeltaModel.ORM.Dialects, DeltaModel.ORM.Driver.SQLDB;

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

procedure Gravar(AId: Int64; AValor: Currency);
var
  St: IDeltaStatement;
begin
  St := Conn.CreateStatement('INSERT INTO cur_t (id, valor) VALUES (:id, :valor)');
  St.Params.SetParam('id', AId);
  St.Params.SetParam('valor', AValor);
  St.Execute;
end;

function LerRaw(AId: Int64): string;
var
  St: IDeltaStatement;
  RS: IDeltaResultSet;
begin
  St := Conn.CreateStatement('SELECT valor FROM cur_t WHERE id = :id');
  St.Params.SetParam('id', AId);
  RS := St.ExecuteQuery;
  if RS.Next then
    Result := RS.AsString(0)
  else
    Result := '<sem linha>';
end;

var
  Acc, Esperado: Currency;
  I: Integer;
  F: TDFCurrencyRequired;
begin
  Conn := TDeltaORM.Connect('sqlite:///:memory:');
  Conn.ExecuteDirect('CREATE TABLE cur_t (id INTEGER PRIMARY KEY, valor TEXT NOT NULL)');

  Gravar(1, StrToCurr('1234.5678'));
  Check(LerRaw(1) = '1234.5678', 'SQLite grava 1234.5678 sem perda (obtido: ' + LerRaw(1) + ')');

  Acc := 0;
  for I := 1 to 10000 do
    Acc := Acc + StrToCurr('0.10');
  Gravar(2, Acc);
  Check(LerRaw(2) = '1000.0000', 'soma de 0,10 x 10000 gravada como 1000.0000 (obtido: ' + LerRaw(2) + ')');

  Gravar(3, StrToCurr('123456789012.3456'));
  Check(LerRaw(3) = '123456789012.3456',
    'valor de 16 digitos preservado (obtido: ' + LerRaw(3) + ')');

  Esperado := StrToCurr('1234.5678');
  F := TDFCurrencyRequired.Create;
  try
    F.Value := LerRaw(3);
    Check(F.AsCurrency = StrToCurr('123456789012.3456'),
      'campo TDFCurrencyRequired recebe texto canonico sem perda');
  finally
    F.Free;
  end;

  DefaultFormatSettings.DecimalSeparator := ',';
  F := TDFCurrencyRequired.Create;
  try
    F.Value := LerRaw(1);
    Check(F.AsCurrency = Esperado,
      'parse do texto canonico independe do separador decimal pt-BR');
  finally
    F.Free;
  end;

  if Fails = 0 then WriteLn('OK') else WriteLn('FALHAS: ', Fails);
  Halt(Fails);
end.
