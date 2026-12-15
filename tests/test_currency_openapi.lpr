program test_currency_openapi;
{$mode objfpc}{$H+}

{ OpenAPI de TDFCurrency: multipleOf 0.0001 (escala 4 do DECIMAL(18,4)). }

uses
  SysUtils, Math, fpjson, jsonparser, DeltaModel, DeltaModel.Fields;

type
  TItemMoeda = class(TDeltaModel)
  private
    FValor: TDFCurrencyRequired;
    FTotal: TDFCurrencyNull;
    FQtd: TDFDoubleRequired;
  published
    property valor: TDFCurrencyRequired read FValor write FValor;
    property total: TDFCurrencyNull read FTotal write FTotal;
    property qtd: TDFDoubleRequired read FQtd write FQtd;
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

function PropriedadeSchema(AJson: TJSONObject; const ANome: string): TJSONObject;
var
  Props: TJSONObject;
begin
  Result := nil;
  Props := AJson.Find('properties', jtObject) as TJSONObject;
  if Props <> nil then
    Result := Props.Find(ANome, jtObject) as TJSONObject;
end;

var
  Raiz: TJSONData;
  Schema: TJSONObject;
  Prop: TJSONObject;
  Passo: Double;
  Bruto: string;
begin
  Bruto := TItemMoeda.SwaggerSchemaObject(False);
  Check(Pos('E-', UpperCase(Bruto)) = 0,
    'texto do schema sem notacao cientifica');
  Check(Pos('"multipleOf" : 0.0001', Bruto) > 0,
    'texto do schema traz multipleOf em decimal fixo 0.0001');

  Raiz := GetJSON(Bruto);
  try
    Schema := Raiz as TJSONObject;

    Prop := PropriedadeSchema(Schema, 'valor');
    Check(Prop <> nil, 'schema de valor existe');
    if Prop <> nil then
    begin
      Check(Prop.Find('multipleOf') <> nil, 'valor (Required) declara multipleOf');
      if Prop.Find('multipleOf') <> nil then
      begin
        Passo := Prop.Floats['multipleOf'];
        Check(Abs(Passo - 0.0001) < 1e-12, 'valor (Required) multipleOf = 0.0001 (obtido ' + FloatToStr(Passo) + ')');
      end;
    end;

    Prop := PropriedadeSchema(Schema, 'total');
    Check(Prop <> nil, 'schema de total existe');
    if Prop <> nil then
      Check((Prop.Find('multipleOf') <> nil) and (Abs(Prop.Floats['multipleOf'] - 0.0001) < 1e-12),
        'total (Null) declara multipleOf 0.0001');

    Prop := PropriedadeSchema(Schema, 'qtd');
    Check((Prop <> nil) and (Prop.Find('multipleOf') = nil),
      'campo Double nao recebe multipleOf (escopo restrito a Currency)');
  finally
    Raiz.Free;
  end;

  if Fails = 0 then WriteLn('OK') else WriteLn('FALHAS: ', Fails);
  Halt(Fails);
end.
