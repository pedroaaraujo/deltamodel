program test_currency_json;
{$mode objfpc}{$H+}

{ Ida e volta JSON de TDFCurrency (escala 4) sem perda de casas decimais. }

uses
  SysUtils, DeltaModel, DeltaModel.Fields;

type
  TItemMoeda = class(TDeltaModel)
  private
    FValor: TDFCurrencyRequired;
  published
    property valor: TDFCurrencyRequired read FValor write FValor;
  end;

var
  Fails: Integer = 0;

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

procedure IdaEVolta(const ATexto: string);
var
  M, N: TItemMoeda;
  J: string;
begin
  M := TItemMoeda.Create;
  N := TItemMoeda.Create;
  try
    M.valor.AsCurrency := StrToCurr(ATexto);
    J := M.ToJson;
    N.FromJson(J);
    Check(N.valor.AsCurrency = StrToCurr(ATexto),
      'JSON ida e volta preserva ' + ATexto + ' (json=' + J + ')');
  finally
    M.Free;
    N.Free;
  end;
end;

begin
  IdaEVolta('1234.5678');
  IdaEVolta('1000.0000');
  IdaEVolta('123456789012.3456');
  IdaEVolta('-0.0001');

  if Fails = 0 then WriteLn('OK') else WriteLn('FALHAS: ', Fails);
  Halt(Fails);
end.
