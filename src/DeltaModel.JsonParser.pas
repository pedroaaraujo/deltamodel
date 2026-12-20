unit DeltaModel.JsonParser;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, TypInfo, Variants,
  DeltaModel, DeltaModel.Fields, DeltaModel.List, DeltaModel.Metadata;

const
  { Limite de aninhamento: evita estouro de pilha com JSON malicioso }
  MAX_JSON_DEPTH = 512;

type
  { TDeltaFastJsonParser: Single-pass JSON parser without DOM tree construction,
    directly populating objects and TCustomDeltaModelList collections.
    Reads TDF* fields, primitive properties, nested objects and lists. A value whose
    JSON type differs from the property type is converted by AssignJsonValue, so both
    readers follow the same rules. }
  TDeltaFastJsonParser = class
  private
    FJson: RawByteString;
    FPtr: PAnsiChar;
    FEnd: PAnsiChar;
    FDepth: Integer;

    procedure SkipWhitespace; inline;
    procedure EnterContainer;
    function NextItem(AClose: AnsiChar): Boolean;
    function ReadHex4(out ACode: Cardinal): Boolean;
    function ReadUnicodeEscape(var ADest: PAnsiChar): Boolean;
    function ReadString(out AStr: string): Boolean;
    function ReadNumber(out AIsFloat: Boolean; out AIntVal: Int64; out AFloatVal: Double): Boolean;
    function ReadBoolean(out AVal: Boolean): Boolean;
    function ReadInteger(ADefault: Int64): Int64;
    function IsNullToken: Boolean;
    procedure ReadKey(out AKey: string);
    procedure SkipValue;
    function RawValue: RawByteString;

    procedure ConvertValue(AObj: TObject; AProp: PDeltaPropItem);
    procedure ParseProperty(AObj: TObject; AProp: PDeltaPropItem);
    procedure ParseField(AObj: TObject; AProp: PDeltaPropItem; AField: TDeltaField);
    procedure ParseHasOne(AObj: TObject; AProp: PDeltaPropItem; AField: TDFHasOne);
    procedure ParseHasMany(AObj: TObject; AProp: PDeltaPropItem; AField: TDFHasMany);
    procedure ParseObject(AObj: TObject);
    procedure ParseItems(AList: TCustomDeltaModelList);
    procedure CheckEnd;
  public
    constructor Create(const AJson: RawByteString);
    procedure ParseIntoObject(AObj: TObject);
    procedure ParseIntoModel(AModel: TDeltaModel);
    procedure ParseIntoList(AList: TCustomDeltaModelList);

    class procedure DeserializeObject(AObj: TObject; const AJson: RawByteString);
    class procedure DeserializeModel(AModel: TDeltaModel; const AJson: RawByteString);
    class procedure DeserializeList(AList: TCustomDeltaModelList; const AJson: RawByteString);
  end;

implementation

uses
  fpjson, jsonparser, DeltaSerialization;

{ TDeltaFastJsonParser }

constructor TDeltaFastJsonParser.Create(const AJson: RawByteString);
begin
  inherited Create;
  FJson := AJson;
  FPtr := PAnsiChar(FJson);
  FEnd := FPtr + Length(FJson);
end;

procedure TDeltaFastJsonParser.SkipWhitespace;
begin
  while (FPtr < FEnd) and (FPtr^ in [#9, #10, #13, ' ']) do
    Inc(FPtr);
end;

procedure TDeltaFastJsonParser.EnterContainer;
begin
  Inc(FDepth);
  if FDepth > MAX_JSON_DEPTH then
    raise Exception.Create('Invalid JSON: nesting too deep');
  Inc(FPtr); // consome '{' ou '['
  SkipWhitespace;
end;

{ Consome ',' (True: há outro item) ou o fechamento do objeto/array (False). }
function TDeltaFastJsonParser.NextItem(AClose: AnsiChar): Boolean;
begin
  SkipWhitespace;
  if FPtr < FEnd then
  begin
    if FPtr^ = ',' then
    begin
      Inc(FPtr);
      SkipWhitespace;
      Exit(True);
    end;
    if FPtr^ = AClose then
    begin
      Inc(FPtr);
      Dec(FDepth);
      Exit(False);
    end;
  end;
  raise Exception.CreateFmt('Invalid JSON: expected "," or "%s"', [AClose]);
end;

{ Lê os 4 dígitos após '\u'; FPtr termina no último dígito. }
function TDeltaFastJsonParser.ReadHex4(out ACode: Cardinal): Boolean;
var
  I: Integer;
begin
  ACode := 0;
  if FEnd - FPtr < 5 then
    Exit(False);
  for I := 1 to 4 do
  begin
    Inc(FPtr);
    case FPtr^ of
      '0'..'9': ACode := ACode * 16 + Cardinal(Ord(FPtr^) - Ord('0'));
      'a'..'f': ACode := ACode * 16 + Cardinal(Ord(FPtr^) - Ord('a') + 10);
      'A'..'F': ACode := ACode * 16 + Cardinal(Ord(FPtr^) - Ord('A') + 10);
    else
      Exit(False);
    end;
  end;
  Result := True;
end;

{ Converte '\uXXXX' (e pares substitutos) em UTF-8, a codificação do próprio JSON.
  Grava em ADest, que avança. O UTF-8 nunca é maior que o escape que substitui. }
function TDeltaFastJsonParser.ReadUnicodeEscape(var ADest: PAnsiChar): Boolean;
var
  Code, Low: Cardinal;
  Saved: PAnsiChar;
begin
  if not ReadHex4(Code) then
    Exit(False);

  if (Code >= $D800) and (Code <= $DBFF) and (FEnd - FPtr > 6) and
     (FPtr[1] = '\') and (FPtr[2] = 'u') then
  begin
    Saved := FPtr;
    Inc(FPtr, 2);
    if not ReadHex4(Low) then
      Exit(False);
    if (Low >= $DC00) and (Low <= $DFFF) then
      Code := $10000 + ((Code - $D800) shl 10) + (Low - $DC00)
    else
      FPtr := Saved;
  end;
  if (Code >= $D800) and (Code <= $DFFF) then
    Code := $FFFD; // substituto sem par

  if Code < $80 then
  begin
    ADest[0] := AnsiChar(Code);
    Inc(ADest);
  end
  else if Code < $800 then
  begin
    ADest[0] := AnsiChar($C0 or (Code shr 6));
    ADest[1] := AnsiChar($80 or (Code and $3F));
    Inc(ADest, 2);
  end
  else if Code < $10000 then
  begin
    ADest[0] := AnsiChar($E0 or (Code shr 12));
    ADest[1] := AnsiChar($80 or ((Code shr 6) and $3F));
    ADest[2] := AnsiChar($80 or (Code and $3F));
    Inc(ADest, 3);
  end
  else
  begin
    ADest[0] := AnsiChar($F0 or (Code shr 18));
    ADest[1] := AnsiChar($80 or ((Code shr 12) and $3F));
    ADest[2] := AnsiChar($80 or ((Code shr 6) and $3F));
    ADest[3] := AnsiChar($80 or (Code and $3F));
    Inc(ADest, 4);
  end;
  Result := True;
end;

{ Localiza o fim do texto e aloca o resultado uma única vez: sem escapes, é uma
  cópia direta; com escapes, o texto final nunca passa do tamanho original. }
function TDeltaFastJsonParser.ReadString(out AStr: string): Boolean;
var
  StartP, CloseP, FirstEscape, Dest: PAnsiChar;
  L: SizeInt;
begin
  AStr := '';
  if (FPtr >= FEnd) or (FPtr^ <> '"') then
    Exit(False);

  Inc(FPtr); // pula aspas de abertura
  StartP := FPtr;
  FirstEscape := nil;
  CloseP := StartP;
  while (CloseP < FEnd) and (CloseP^ <> '"') do
  begin
    if CloseP^ = '\' then
    begin
      if FirstEscape = nil then
        FirstEscape := CloseP;
      Inc(CloseP); // o caractere escapado não encerra o texto
    end;
    Inc(CloseP);
  end;
  if CloseP >= FEnd then
    Exit(False);

  if FirstEscape = nil then
  begin
    SetString(AStr, StartP, CloseP - StartP);
    FPtr := CloseP + 1; // consome aspas de fechamento
    Exit(True);
  end;

  SetLength(AStr, CloseP - StartP);
  Dest := PAnsiChar(AStr);
  L := FirstEscape - StartP;
  if L > 0 then
  begin
    Move(StartP^, Dest^, L);
    Inc(Dest, L);
  end;
  FPtr := FirstEscape;

  while FPtr < CloseP do
  begin
    if FPtr^ <> '\' then
    begin
      Dest^ := FPtr^;
      Inc(Dest);
      Inc(FPtr);
      Continue;
    end;
    Inc(FPtr);
    if FPtr^ = 'u' then
    begin
      if not ReadUnicodeEscape(Dest) then
        Exit(False);
    end
    else
    begin
      case FPtr^ of
        '"', '\', '/': Dest^ := FPtr^;
        'b': Dest^ := #8;
        'f': Dest^ := #12;
        'n': Dest^ := #10;
        'r': Dest^ := #13;
        't': Dest^ := #9;
      else
        Exit(False);
      end;
      Inc(Dest);
    end;
    Inc(FPtr);
  end;

  SetLength(AStr, Dest - PAnsiChar(AStr));
  FPtr := CloseP + 1; // consome aspas de fechamento
  Result := True;
end;

function TDeltaFastJsonParser.ReadNumber(out AIsFloat: Boolean; out AIntVal: Int64; out AFloatVal: Double): Boolean;
var
  StartP: PAnsiChar;
  NumStr: string;
  FS: TFormatSettings;
begin
  AIsFloat := False;
  AIntVal := 0;
  AFloatVal := 0.0;
  StartP := FPtr;

  if (FPtr < FEnd) and (FPtr^ = '-') then
    Inc(FPtr);

  while (FPtr < FEnd) and (FPtr^ in ['0'..'9']) do
    Inc(FPtr);

  if (FPtr < FEnd) and (FPtr^ = '.') then
  begin
    AIsFloat := True;
    Inc(FPtr);
    while (FPtr < FEnd) and (FPtr^ in ['0'..'9']) do
      Inc(FPtr);
  end;

  if (FPtr < FEnd) and (FPtr^ in ['e', 'E']) then
  begin
    AIsFloat := True;
    Inc(FPtr);
    if (FPtr < FEnd) and (FPtr^ in ['+', '-']) then
      Inc(FPtr);
    while (FPtr < FEnd) and (FPtr^ in ['0'..'9']) do
      Inc(FPtr);
  end;

  SetString(NumStr, StartP, FPtr - StartP);
  if NumStr.IsEmpty then
    Exit(False);

  FS := DefaultFormatSettings;
  FS.DecimalSeparator := '.';

  if AIsFloat then
    Result := TryStrToFloat(NumStr, AFloatVal, FS)
  else
  begin
    Result := TryStrToInt64(NumStr, AIntVal);
    if not Result then
    begin
      AIsFloat := True;
      Result := TryStrToFloat(NumStr, AFloatVal, FS);
    end;
  end;
end;

function TDeltaFastJsonParser.ReadBoolean(out AVal: Boolean): Boolean;
begin
  AVal := False;
  if (FEnd - FPtr >= 4) and (FPtr[0] = 't') and (FPtr[1] = 'r') and (FPtr[2] = 'u') and (FPtr[3] = 'e') then
  begin
    AVal := True;
    Inc(FPtr, 4);
    Exit(True);
  end;

  if (FEnd - FPtr >= 5) and (FPtr[0] = 'f') and (FPtr[1] = 'a') and (FPtr[2] = 'l') and (FPtr[3] = 's') and (FPtr[4] = 'e') then
  begin
    AVal := False;
    Inc(FPtr, 5);
    Exit(True);
  end;

  Result := False;
end;

function TDeltaFastJsonParser.IsNullToken: Boolean;
begin
  if (FEnd - FPtr >= 4) and (FPtr[0] = 'n') and (FPtr[1] = 'u') and (FPtr[2] = 'l') and (FPtr[3] = 'l') then
  begin
    Inc(FPtr, 4);
    Exit(True);
  end;
  Result := False;
end;

{ Lê um inteiro; qualquer outro tipo é ignorado e devolve ADefault. }
function TDeltaFastJsonParser.ReadInteger(ADefault: Int64): Int64;
var
  IsFloat: Boolean;
  FloatVal: Double;
begin
  Result := ADefault;
  if (FPtr < FEnd) and (FPtr^ in ['-', '0'..'9']) then
  begin
    if not ReadNumber(IsFloat, Result, FloatVal) then
      raise Exception.Create('Invalid JSON number');
    if IsFloat then
      Result := ADefault;
  end
  else
    SkipValue;
end;

procedure TDeltaFastJsonParser.ReadKey(out AKey: string);
begin
  if not ReadString(AKey) then
    raise Exception.Create('Invalid JSON object: expected key');
  SkipWhitespace;
  if (FPtr >= FEnd) or (FPtr^ <> ':') then
    raise Exception.Create('Invalid JSON object: expected ":"');
  Inc(FPtr); // consome ':'
  SkipWhitespace;
  if FPtr >= FEnd then
    raise Exception.Create('Invalid JSON object: unexpected end of input');
end;

procedure TDeltaFastJsonParser.SkipValue;
var
  StrVal: string;
  IsFloat, BoolVal, Valid: Boolean;
  IntVal: Int64;
  FloatVal: Double;
begin
  SkipWhitespace;
  if FPtr >= FEnd then
    raise Exception.Create('Invalid JSON: unexpected end of input');

  Valid := True;
  case FPtr^ of
    '"':
      Valid := ReadString(StrVal);
    '{':
    begin
      EnterContainer;
      if (FPtr < FEnd) and (FPtr^ = '}') then
        NextItem('}')
      else
        repeat
          ReadKey(StrVal);
          SkipValue;
        until not NextItem('}');
    end;
    '[':
    begin
      EnterContainer;
      if (FPtr < FEnd) and (FPtr^ = ']') then
        NextItem(']')
      else
        repeat
          SkipValue;
        until not NextItem(']');
    end;
    't', 'f':
      Valid := ReadBoolean(BoolVal);
    'n':
      Valid := IsNullToken;
    '-', '0'..'9':
      Valid := ReadNumber(IsFloat, IntVal, FloatVal);
  else
    Valid := False;
  end;

  if not Valid then
    raise Exception.Create('Invalid JSON value');
end;

{ Consome o valor e devolve o texto original dele. }
function TDeltaFastJsonParser.RawValue: RawByteString;
var
  StartP: PAnsiChar;
begin
  StartP := FPtr;
  SkipValue;
  SetString(Result, StartP, FPtr - StartP);
end;

{ Tipo do JSON diferente do tipo da propriedade: usa as regras do leitor completo. }
procedure TDeltaFastJsonParser.ConvertValue(AObj: TObject; AProp: PDeltaPropItem);
var
  Data: TJSONData;
begin
  Data := GetJSON(RawValue);
  try
    AssignJsonValue(AObj, AProp, Data);
  finally
    Data.Free;
  end;
end;

procedure TDeltaFastJsonParser.ParseField(AObj: TObject; AProp: PDeltaPropItem; AField: TDeltaField);
var
  StrVal: string;
  IsFloat, BoolVal: Boolean;
  IntVal: Int64;
  FloatVal: Double;
  IsDate: Boolean;
begin
  if not AField.Visible then
  begin
    SkipValue;
    Exit;
  end;

  if AField is TDFHasOne then
  begin
    ParseHasOne(AObj, AProp, TDFHasOne(AField));
    Exit;
  end;
  if AField is TDFHasMany then
  begin
    ParseHasMany(AObj, AProp, TDFHasMany(AField));
    Exit;
  end;
  if AField is TDFListBase then
  begin
    if IsNullToken then
      AField.Clear
    else if FPtr^ <> '[' then
      raise Exception.CreateFmt('Invalid value for "%s.%s". Esperado um array JSON.', [AObj.ClassName, AProp^.Name])
    else
      TDFListBase(AField).LoadFromJsonText(string(RawValue));
    Exit;
  end;

  if IsNullToken then
  begin
    AField.Clear;
    Exit;
  end;

  IsDate := AField.FieldKind = dfkDateTime;
  if not ((FPtr^ = '"') or ((not IsDate) and (FPtr^ in ['t', 'f', '-', '0'..'9']))) then
  begin
    ConvertValue(AObj, AProp);
    Exit;
  end;

  try
    if FPtr^ = '"' then
    begin
      if not ReadString(StrVal) then
        raise Exception.Create('Invalid JSON string');
      if IsDate then
        DateTimeToField(AField, StrVal)
      else
        AField.SetAsString(StrVal);
    end
    else if FPtr^ in ['t', 'f'] then
    begin
      if not ReadBoolean(BoolVal) then
        raise Exception.Create('Invalid JSON boolean');
      AField.AsBoolean := BoolVal;
    end
    else
    begin
      if not ReadNumber(IsFloat, IntVal, FloatVal) then
        raise Exception.Create('Invalid JSON number');
      if not IsFloat then
        AField.AsInt64 := IntVal
      else if AField.FieldKind = dfkInteger then
        AField.AsInt64 := Round(FloatVal)
      else
        AField.AsFloat := FloatVal;
    end;
  except
    on E: Exception do
      raise Exception.CreateFmt('Invalid value for "%s.%s". %s', [AObj.ClassName, AProp^.Name, E.Message]);
  end;
end;

procedure TDeltaFastJsonParser.ParseHasOne(AObj: TObject; AProp: PDeltaPropItem; AField: TDFHasOne);
begin
  if FPtr^ <> '{' then
  begin
    ConvertValue(AObj, AProp);
    Exit;
  end;

  if (AField.Model = nil) and (AField.RelationClass <> nil) then
    AField.Model := TDeltaModelClass(AField.RelationClass).Create;
  if AField.Model <> nil then
    ParseObject(AField.Model)
  else
    SkipValue;
end;

procedure TDeltaFastJsonParser.ParseHasMany(AObj: TObject; AProp: PDeltaPropItem; AField: TDFHasMany);
var
  ChildObj: TObject;
begin
  if (FPtr^ <> '[') or (AField.RelationClass = nil) then
  begin
    ConvertValue(AObj, AProp);
    Exit;
  end;

  AField.Clear;
  EnterContainer;
  if (FPtr < FEnd) and (FPtr^ = ']') then
  begin
    NextItem(']');
    Exit;
  end;
  repeat
    if (FPtr < FEnd) and (FPtr^ = '{') then
    begin
      ChildObj := TDeltaModelClass(AField.RelationClass).Create;
      AField.Add(ChildObj);
      ParseObject(ChildObj);
    end
    else
      SkipValue;
  until not NextItem(']');
end;

procedure TDeltaFastJsonParser.ParseProperty(AObj: TObject; AProp: PDeltaPropItem);
var
  StrVal: string;
  IsFloat, BoolVal: Boolean;
  IntVal: Int64;
  FloatVal: Double;
  PropObj: TObject;
begin
  if AProp^.IsClass then
  begin
    PropObj := GetObjectProp(AObj, AProp^.PropInfo);
    if PropObj is TDeltaField then
      ParseField(AObj, AProp, TDeltaField(PropObj))
    else
    begin
      PropObj := EnsureObjectProp(AObj, AProp);
      if PropObj is TCustomDeltaModelList then
        TCustomDeltaModelList(PropObj).FromJson(string(RawValue))
      else if (FPtr^ = '{') and (PropObj <> nil) then
        ParseObject(PropObj)
      else
        SkipValue;
    end;
    Exit;
  end;

  // Só os pares de tipo exatos são lidos direto; o resto passa por ConvertValue.
  if (FPtr^ = '"') and (AProp^.PropKind in [tkSString, tkLString, tkAString, tkWString, tkUString]) then
  begin
    if not ReadString(StrVal) then
      raise Exception.Create('Invalid JSON string');
    SetStrProp(AObj, AProp^.PropInfo, StrVal);
  end
  else if (FPtr^ in ['t', 'f']) and (AProp^.PropKind = tkBool) then
  begin
    if not ReadBoolean(BoolVal) then
      raise Exception.Create('Invalid JSON boolean');
    SetOrdProp(AObj, AProp^.PropInfo, Ord(BoolVal));
  end
  else if (FPtr^ in ['-', '0'..'9']) and (AProp^.PropKind in [tkInteger, tkInt64, tkQWord, tkFloat]) then
  begin
    if not ReadNumber(IsFloat, IntVal, FloatVal) then
      raise Exception.Create('Invalid JSON number');
    if AProp^.PropKind = tkFloat then
    begin
      if not IsFloat then
        FloatVal := IntVal;
      SetFloatProp(AObj, AProp^.PropInfo, FloatVal);
    end
    else
    begin
      if IsFloat then
        IntVal := Round(FloatVal);
      SetOrdProp(AObj, AProp^.PropInfo, IntVal);
    end;
  end
  else
  begin
    ConvertValue(AObj, AProp); // também trata null e a marca de nulo
    Exit;
  end;

  if AObj is TDeltaModel then
    TDeltaModel(AObj).ClearNull(AProp^.Index);
end;

procedure TDeltaFastJsonParser.ParseObject(AObj: TObject);
var
  KeyName: string;
  Info: TRTTIClassInfo;
  Prop: PDeltaPropItem;
  FMeta: PDeltaFieldMeta;
begin
  SkipWhitespace;
  if (FPtr >= FEnd) or (FPtr^ <> '{') then
    raise Exception.Create('Invalid JSON object: expected "{"');

  Info := TRTTICache.GetClassProps(AObj.ClassType);
  EnterContainer;
  if (FPtr < FEnd) and (FPtr^ = '}') then
  begin
    NextItem('}');
    Exit;
  end;

  repeat
    ReadKey(KeyName);

    Prop := Info.FindProp(KeyName);
    if (Prop = nil) and (AObj is TDeltaModel) then
    begin
      // Aceita também o nome da coluna.
      FMeta := TRTTICache.GetModelMetadata(AObj.ClassType).FindField(KeyName);
      if FMeta <> nil then
        Prop := Info.FindProp(FMeta^.PropName);
    end;

    if (Prop <> nil) and CanDeserializeProp(AObj, Prop) then
      ParseProperty(AObj, Prop)
    else
      SkipValue;
  until not NextItem('}');
end;

{ Lê o array de itens; FPtr está no '['. }
procedure TDeltaFastJsonParser.ParseItems(AList: TCustomDeltaModelList);
var
  NewObj: TObject;
begin
  EnterContainer;
  if (FPtr < FEnd) and (FPtr^ = ']') then
  begin
    NextItem(']');
    Exit;
  end;
  repeat
    if (FPtr >= FEnd) or (FPtr^ <> '{') then
      raise Exception.Create('Invalid JSON array: expected object');
    NewObj := AList.NewItem;
    AList.AddObj(NewObj);
    ParseObject(NewObj);
  until not NextItem(']');
end;

procedure TDeltaFastJsonParser.CheckEnd;
begin
  SkipWhitespace;
  if FPtr < FEnd then
    raise Exception.Create('Invalid JSON: unexpected content after the value');
end;

procedure TDeltaFastJsonParser.ParseIntoObject(AObj: TObject);
begin
  if AObj = nil then Exit;
  ParseObject(AObj);
  CheckEnd;
end;

procedure TDeltaFastJsonParser.ParseIntoModel(AModel: TDeltaModel);
begin
  ParseIntoObject(AModel);
end;

procedure TDeltaFastJsonParser.ParseIntoList(AList: TCustomDeltaModelList);
var
  Key: string;
  HasItems: Boolean;
  Page, PageSize, TotalRecords, TotalPages: Int64;
begin
  if (AList = nil) or (AList.GetModelClass = nil) then Exit;

  SkipWhitespace;
  if (FPtr >= FEnd) or not (FPtr^ in ['{', '[']) then
    raise Exception.Create('Expected a JSON Array or Paginated Object with items/data array');

  AList.ClearList;

  // 1. Support direct array: [ {...}, {...} ]
  if FPtr^ = '[' then
  begin
    ParseItems(AList);
    CheckEnd;
    AList.total_records := AList.Count;
    if AList.Count > 0 then
      AList.page_size := AList.Count
    else
      AList.page_size := 20;
    Exit;
  end;

  // 2. Support paginated envelope: {"items": [...], "page": 1, "page_size": 10, ...}
  HasItems := False;
  Page := 1;
  PageSize := 20;
  TotalRecords := 0;
  TotalPages := 1;
  EnterContainer;
  if (FPtr < FEnd) and (FPtr^ = '}') then
    NextItem('}')
  else
    repeat
      ReadKey(Key);

      if SameText(Key, 'items') and (FPtr^ = '[') then
      begin
        // 'items' prevalece sobre 'data', em qualquer ordem.
        AList.ClearList;
        ParseItems(AList);
        HasItems := True;
      end
      else if SameText(Key, 'data') and (FPtr^ = '[') and (not HasItems) then
        ParseItems(AList)
      else if SameText(Key, 'page') then
        Page := ReadInteger(1)
      else if SameText(Key, 'page_size') then
        PageSize := ReadInteger(20)
      else if SameText(Key, 'total_records') then
        TotalRecords := ReadInteger(0)
      else if SameText(Key, 'total_pages') then
        TotalPages := ReadInteger(1)
      else
        SkipValue;
    until not NextItem('}');
  CheckEnd;

  if TotalRecords = 0 then
    TotalRecords := AList.Count;
  AList.page := Page;
  AList.page_size := PageSize;
  AList.total_records := TotalRecords;
  AList.total_pages := TotalPages;
end;

class procedure TDeltaFastJsonParser.DeserializeObject(AObj: TObject; const AJson: RawByteString);
var
  Parser: TDeltaFastJsonParser;
begin
  if Length(AJson) = 0 then Exit;
  Parser := TDeltaFastJsonParser.Create(AJson);
  try
    Parser.ParseIntoObject(AObj);
  finally
    Parser.Free;
  end;
end;

class procedure TDeltaFastJsonParser.DeserializeModel(AModel: TDeltaModel; const AJson: RawByteString);
begin
  DeserializeObject(AModel, AJson);
end;

class procedure TDeltaFastJsonParser.DeserializeList(AList: TCustomDeltaModelList; const AJson: RawByteString);
var
  Parser: TDeltaFastJsonParser;
begin
  Parser := TDeltaFastJsonParser.Create(AJson);
  try
    Parser.ParseIntoList(AList);
  finally
    Parser.Free;
  end;
end;

end.
