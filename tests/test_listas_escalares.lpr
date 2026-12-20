program test_listas_escalares;
{$mode objfpc}{$H+}

{ Listas de valores escalares (TDFListInt64, TDFListInteger, TDFListString,
  TDFListDouble, TDFListBoolean): leitura e escrita JSON, rejeição de itens
  inválidos sem alterar a lista anterior, null, round-trip e esquema OpenAPI.
  Sai com código 1 se algum caso falhar. }

uses
  SysUtils, Variants, fpjson, DeltaModel, DeltaModel.Fields;

type
  TListasModel = class(TDeltaModel)
  private
    FIds: TDFListInt64;
    FCodigos: TDFListInteger;
    FTags: TDFListString;
    FPesos: TDFListDouble;
    FFlags: TDFListBoolean;
  published
    property ids: TDFListInt64 read FIds write FIds;
    property codigos: TDFListInteger read FCodigos write FCodigos;
    property tags: TDFListString read FTags write FTags;
    property pesos: TDFListDouble read FPesos write FPesos;
    property flags: TDFListBoolean read FFlags write FFlags;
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

function FalhaAoLer(const AJson: string): Boolean;
var
  M: TListasModel;
begin
  M := TListasModel.Create;
  try
    try
      M.FromJson(AJson);
      Result := False;
    except
      on E: Exception do
        Result := True;
    end;
  finally
    M.Free;
  end;
end;

procedure TestLeituraEEscritaInt64;
var
  M: TListasModel;
  Saida: string;
begin
  M := TListasModel.Create;
  try
    M.FromJson('{"ids":[10,20,30]}');
    Check(M.Ids.Count = 3, 'Int64: lê 3 itens');
    Check(M.Ids.ItemAt(0) = 10, 'Int64: primeiro item é 10');
    Check(M.Ids.ItemAt(2) = 30, 'Int64: último item é 30');
    Saida := string(M.ToJson);
    Check(Pos('"ids":[10,20,30]', Saida) > 0, 'Int64: escreve "ids":[10,20,30]');
    Check(M.ToJsonObj.Find('ids') is TJSONArray, 'Int64: ToJsonObj emite array JSON real');
    Check((TJSONArray(M.ToJsonObj.Find('ids')).Count = 3) and
      (TJSONArray(M.ToJsonObj.Find('ids')).Integers[2] = 30),
      'Int64: ToJsonObj preserva os valores');
  finally
    M.Free;
  end;
end;

procedure TestNullELista;
var
  M: TListasModel;
begin
  M := TListasModel.Create;
  try
    M.FromJson('{"ids":[1,2]}');
    M.FromJson('{"ids":null}');
    Check(M.Ids.Count = 0, 'null limpa a lista');
    Check(M.Ids.IsNull, 'lista vazia é nula');
    M.FromJson('{"ids":[]}');
    Check(M.Ids.Count = 0, 'lista vazia é aceita');
  finally
    M.Free;
  end;
end;

procedure TestRejeicoesInt64;
begin
  Check(FalhaAoLer('{"ids":[1.5]}'), 'Int64 rejeita decimal 1.5');
  Check(FalhaAoLer('{"ids":["1"]}'), 'Int64 rejeita texto "1"');
  Check(FalhaAoLer('{"ids":[true]}'), 'Int64 rejeita booleano');
  Check(FalhaAoLer('{"ids":[null]}'), 'Int64 rejeita item nulo');
  Check(FalhaAoLer('{"ids":5}'), 'Int64 rejeita escalar no lugar de array');
  Check(FalhaAoLer('{"ids":[1,'), 'Int64 rejeita JSON malformado');
  Check(FalhaAoLer('{"ids":[{"id":1}]}'), 'Int64 rejeita objeto como item');
end;

procedure TestRejeicaoPreservaListaAnterior;
var
  M: TListasModel;
begin
  M := TListasModel.Create;
  try
    M.FromJson('{"ids":[7,8]}');
    try
      M.FromJson('{"ids":[1,"x"]}');
    except
      on E: Exception do ;
    end;
    Check((M.Ids.Count = 2) and (M.Ids.ItemAt(0) = 7),
      'lista inválida não altera o conteúdo anterior');
  finally
    M.Free;
  end;
end;

procedure TestInteiroFaixa32;
var
  M: TListasModel;
begin
  M := TListasModel.Create;
  try
    M.FromJson('{"codigos":[2147483647,-2147483648]}');
    Check(M.Codigos.Count = 2, 'Integer aceita limites de 32 bits');
    Check(FalhaAoLer('{"codigos":[2147483648]}'), 'Integer rejeita 2147483648');
  finally
    M.Free;
  end;
end;

procedure TestStringEscape;
var
  M, N: TListasModel;
  Saida: string;
begin
  M := TListasModel.Create;
  N := TListasModel.Create;
  try
    M.FromJson('{"tags":["a\"b","linha\nnova","x"]}');
    Check(M.Tags.Count = 3, 'String: lê 3 itens com escape');
    Check(M.Tags.ItemAt(0) = 'a"b', 'String: desfaz escape de aspas');
    Saida := string(M.ToJson);
    N.FromJson(Saida);
    Check((N.Tags.Count = 3) and (N.Tags.ItemAt(1) = 'linha' + #10 + 'nova'),
      'String: round-trip preserva quebra de linha');
    Check(FalhaAoLer('{"tags":[1]}'), 'String rejeita número');
  finally
    M.Free;
    N.Free;
  end;
end;

procedure TestDoubleEBoolean;
var
  M: TListasModel;
  Saida: string;
begin
  M := TListasModel.Create;
  try
    M.FromJson('{"pesos":[1.5,2,-0.25],"flags":[true,false]}');
    Check(M.Pesos.Count = 3, 'Double: lê 3 itens');
    Check(Abs(M.Pesos.ItemAt(0) - 1.5) < 1e-9, 'Double: 1.5 preservado');
    Saida := string(M.ToJson);
    Check(Pos('"pesos":[1.5,2,-0.25]', Saida) > 0, 'Double: escreve decimal com ponto');
    Check(Pos('"flags":[true,false]', Saida) > 0, 'Boolean: escreve true/false');
    Check(FalhaAoLer('{"flags":[1]}'), 'Boolean rejeita número');
    Check(FalhaAoLer('{"pesos":["1.5"]}'), 'Double rejeita texto');
  finally
    M.Free;
  end;
end;

procedure TestEsquemaOpenApi;
var
  L: TDFListInt64;
  T: TDFListString;
begin
  L := TDFListInt64.Create;
  T := TDFListString.Create;
  try
    Check(L.SwaggerDataType = 'array', 'OpenAPI: lista é type array');
    Check(L.ItemSwaggerType = 'integer', 'OpenAPI: itens Int64 são integer');
    Check(L.ItemSwaggerFormat = 'int64', 'OpenAPI: itens Int64 têm format int64');
    Check(T.ItemSwaggerType = 'string', 'OpenAPI: itens String são string');
    Check(L.IsVirtual, 'lista é virtual (não gera coluna)');
  finally
    L.Free;
    T.Free;
  end;
end;

begin
  TestLeituraEEscritaInt64;
  TestNullELista;
  TestRejeicoesInt64;
  TestRejeicaoPreservaListaAnterior;
  TestInteiroFaixa32;
  TestStringEscape;
  TestDoubleEBoolean;
  TestEsquemaOpenApi;

  if Fails = 0 then
    WriteLn('TODOS OS CASOS PASSARAM')
  else
    WriteLn('FALHAS: ', Fails);
  Halt(Ord(Fails > 0));
end.
