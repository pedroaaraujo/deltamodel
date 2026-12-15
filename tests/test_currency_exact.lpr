program test_currency_exact;

{$mode ObjFPC}{$H+}

uses
  SysUtils, DeltaModel.Fields, DeltaModel.ORM.Dialect.SQLite, DeltaModel.ORM.Types;

var
  GFailed: Integer = 0;

procedure Check(const ACond: Boolean; const AMsg: string);
begin
  if ACond then WriteLn('  [PASS] ', AMsg)
  else begin
    Inc(GFailed);
    WriteLn('  [FAIL] ', AMsg);
  end;
end;

procedure TestSomaExata;
var
  Acc, Dez: Currency;
  I: Integer;
begin
  Dez := 0.10;
  Acc := 0;
  for I := 1 to 10000 do
    Acc := Acc + Dez;
  Check(Acc = 1000.00, 'somar 0,10 dez mil vezes resulta exatamente 1000,00 (igualdade estrita)');
end;

procedure TestCampoNulo;
var
  F: TDFCurrencyNull;
begin
  F := TDFCurrencyNull.Create;
  try
    Check(F.IsNull, 'TDFCurrencyNull inicia nulo');
    F.Value := Null;
    Check(F.IsNull, 'atribuir Null mantém o campo nulo');
  finally
    F.Free;
  end;
end;

procedure TestIsolamentoCampos;
var
  A, B: TDFCurrencyNull;
begin
  A := TDFCurrencyNull.Create;
  B := TDFCurrencyNull.Create;
  try
    A.Value := 0.10;
    Check(B.IsNull, 'valor de um campo não vaza para outro campo');
  finally
    A.Free;
    B.Free;
  end;
end;

procedure TestSQLiteSemPontoFlutuante;
var
  D: TSQLiteDDLDialect;
  F: TDFCurrencyRequired;
  T: string;
begin
  D := TSQLiteDDLDialect.Create;
  F := TDFCurrencyRequired.Create;
  try
    T := UpperCase(D.ColumnTypeDDL(F, Default(TDeltaServerInfo)));
    Check(Pos('REAL', T) = 0, 'SQLite não armazena Currency como REAL (float): tipo=' + T);
    Check(Pos('DOUBLE', T) = 0, 'SQLite não armazena Currency como DOUBLE: tipo=' + T);
  finally
    F.Free;
    D.Free;
  end;
end;

begin
  WriteLn('=== Currency exato (DESENV-1842) ===');
  TestSomaExata;
  TestCampoNulo;
  TestIsolamentoCampos;
  TestSQLiteSemPontoFlutuante;
  if GFailed > 0 then
  begin
    WriteLn('FALHAS: ', GFailed);
    Halt(1);
  end;
  WriteLn('OK');
end.
