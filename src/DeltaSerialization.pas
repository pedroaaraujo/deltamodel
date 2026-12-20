unit DeltaSerialization;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, fpjson, jsonparser, TypInfo, Variants, fgl,
  DeltaModel.Fields, DeltaModel.List, DeltaModel.Metadata;

procedure Deserialize(Obj: TObject; JsonString: string);
procedure DeserializeObj(Obj: TObject; JsonData: TJSONObject);
{ Regras compartilhadas entre DeserializeObj e TDeltaFastJsonParser }
function CanDeserializeProp(Obj: TObject; PropItem: PDeltaPropItem): Boolean;
function EnsureObjectProp(Obj: TObject; PropItem: PDeltaPropItem): TObject;
procedure AssignJsonValue(Obj: TObject; PropItem: PDeltaPropItem; PropValue: TJSONData);
function Serialize(Obj: TObject): RawByteString;
function SerializeToJsonObj(Obj: TObject): TJSONObject;

procedure DeserializeCSVToList(AList: TCustomDeltaModelList; const ACSVString: string; ADelimiter: Char = ';');
function SerializeListToCSV(AList: TCustomDeltaModelList; ADelimiter: Char = ';'): string;

procedure CopyObject(AFrom, ATo: TObject);

implementation

uses
  DeltaModel, DeltaModel.JsonParser, DeltaModel.JsonStreamer;

type
  { TDeltaJSONFloat }

  TDeltaJSONFloat = class(TJSONFloatNumber)
  protected
    function GetAsJSON: TJSONStringType; override;
  end;

function TDeltaJSONFloat.GetAsJSON: TJSONStringType;
begin
  Result := TDeltaFastJsonStreamer.FormatFloatFixed(AsFloat, 8);
end;

function CreateModelInstance(AClass: TClass): TObject;
begin
  if AClass = nil then
    Exit(nil);
  if AClass.InheritsFrom(TDeltaModel) then
    Result := TDeltaModelClass(AClass).Create
  else
    Result := AClass.Create;
end;

procedure Deserialize(Obj: TObject; JsonString: string);
var
  RawData: TJSONData;
begin
  if (Obj = nil) or JsonString.Trim.IsEmpty then
    Exit;

  if JsonString.TrimLeft.StartsWith('{') then
  begin
    TDeltaFastJsonParser.DeserializeObject(Obj, RawByteString(JsonString));
    Exit;
  end;

  // Conteúdo que não é objeto: só valida a sintaxe, não há o que atribuir.
  RawData := GetJSON(JsonString, False);
  RawData.Free;
end;

function CanDeserializeProp(Obj: TObject; PropItem: PDeltaPropItem): Boolean;
begin
  if PropItem^.HasSetProc then
    Exit(True);
  if (not PropItem^.IsClass) or (not PropItem^.HasGetProc) then
    Exit(False);
  if PropItem^.IsDeltaField then
    Exit(True);
  // Objeto sem setter: preenche a instância que o modelo já criou.
  // Lista sem setter continua sob responsabilidade do próprio modelo.
  Result := (not PropItem^.IsDeltaModelList) and
    (GetObjectProp(Obj, PropItem^.PropInfo) <> nil);
end;

function EnsureObjectProp(Obj: TObject; PropItem: PDeltaPropItem): TObject;
begin
  Result := GetObjectProp(Obj, PropItem^.PropInfo);
  if Result = nil then
  begin
    Result := CreateModelInstance(PropItem^.ClassType);
    SetObjectProp(Obj, PropItem^.PropInfo, Result);
  end;
end;

procedure AssignJsonValue(Obj: TObject; PropItem: PDeltaPropItem; PropValue: TJSONData);
var
  PropInfo: PPropInfo;
  PropType: PTypeInfo;
  K: Integer;
  ChildObj, PropObj: TObject;
  PropName: string;
begin
  PropInfo := PropItem^.PropInfo;
  PropName := PropItem^.Name;

  if (PropValue.JSONType = jtNull) and not (PropInfo^.PropType^.Kind = tkClass) then
  begin
    if Obj is TDeltaModel then
      TDeltaModel(Obj).SetNull(PropItem^.Index);
    Exit;
  end
  else if (Obj is TDeltaModel) and not (PropInfo^.PropType^.Kind = tkClass) then
  begin
    TDeltaModel(Obj).ClearNull(PropItem^.Index);
  end;

  PropType := PropInfo^.PropType;
  case PropType^.Kind of
    tkString, tkWString, tkLString, tkAString, tkChar, tkWChar, tkUnicodeString:
    begin
      SetStrProp(Obj, PropInfo, PropValue.AsString);
    end;

    tkInteger, tkInt64:
      SetOrdProp(Obj, PropInfo, PropValue.AsInt64);

    tkBool:
      SetOrdProp(Obj, PropInfo, Ord(PropValue.AsBoolean));

    tkEnumeration:
    begin
      if PropValue.JSONType = jtString then
        SetOrdProp(Obj, PropInfo, GetEnumValue(PropType, PropValue.AsString))
      else
        SetOrdProp(Obj, PropInfo, PropValue.AsInteger);
    end;

    tkFloat:
      SetFloatProp(Obj, PropInfo, PropValue.AsFloat);

    tkVariant:
      SetVariantProp(Obj, PropInfo, PropValue.Value);

    tkClass:
    begin
      PropObj := GetObjectProp(Obj, PropInfo);

      if (PropObj is TDeltaField) then
      begin
        try
          if not (PropObj as TDeltaField).Visible then
            Exit;

          if (PropObj is TDFHasOne) then
          begin
            if (PropValue.JSONType = jtNull) then
              (PropObj as TDFHasOne).Clear
            else if (PropValue is TJSONObject) then
            begin
              if (PropObj as TDFHasOne).Model = nil then
              begin
                if (PropObj as TDFHasOne).RelationClass <> nil then
                  (PropObj as TDFHasOne).Model := CreateModelInstance((PropObj as TDFHasOne).RelationClass);
              end;
              if Assigned((PropObj as TDFHasOne).Model) then
                DeserializeObj((PropObj as TDFHasOne).Model, TJSONObject(PropValue));
            end;
          end
          else if (PropObj is TDFListBase) then
          begin
            if PropValue.JSONType = jtNull then
              TDFListBase(PropObj).Clear
            else
              TDFListBase(PropObj).LoadFromJsonData(PropValue);
          end
          else if (PropObj is TDFHasMany) then
          begin
            (PropObj as TDFHasMany).Clear;
            if (PropValue is TJSONArray) and ((PropObj as TDFHasMany).RelationClass <> nil) then
            begin
              for K := 0 to TJSONArray(PropValue).Count - 1 do
              begin
                ChildObj := CreateModelInstance((PropObj as TDFHasMany).RelationClass);
                if TJSONArray(PropValue)[K] is TJSONObject then
                  DeserializeObj(ChildObj, TJSONObject(TJSONArray(PropValue)[K]));
                (PropObj as TDFHasMany).Add(ChildObj);
              end;
            end;
          end
          else if (PropObj is TDFDateRequired) or (PropObj is TDFDateNull) or
             (PropObj is TDFTimeRequired) or (PropObj is TDFTimeNull) or
             (PropObj is TDFDateTimeRequired) or (PropObj is TDFDateTimeNull) then
          begin
            if (PropValue.JSONType = jtNull) then
              (PropObj as TDeltaField).Clear
            else
              DateTimeToField((PropObj as TDeltaField), PropValue.AsString);
          end
          else
          begin
            case PropValue.JSONType of
              jtNumber:
                begin
                  if (PropObj is TDFIntNull) or (PropObj is TDFIntRequired) or
                     (PropObj is TDFInt64Null) or (PropObj is TDFInt64Required) then
                    (PropObj as TDeltaField).Value := PropValue.AsInt64
                  else
                    (PropObj as TDeltaField).Value := PropValue.AsFloat;
                end;
              jtString:  (PropObj as TDeltaField).Value := PropValue.AsString;
              jtBoolean: (PropObj as TDeltaField).Value := PropValue.AsBoolean;
              jtNull:    (PropObj as TDeltaField).Value := Null;
            else
              raise Exception.Create('Incompatible type');
            end;
          end;
        except
          on E: Exception do
            raise Exception.CreateFmt('Invalid value for "%s.%s". %s', [Obj.ClassName, PropName, E.Message]);
        end;
      end
      else
      begin
        PropObj := EnsureObjectProp(Obj, PropItem);

        if PropObj is TCustomDeltaModelList then
          TCustomDeltaModelList(PropObj).FromJson(PropValue.AsJSON)
        else if PropValue is TJSONObject then
          DeserializeObj(PropObj, TJSONObject(PropValue));
      end;
    end;
  end;
end;

procedure DeserializeObj(Obj: TObject; JsonData: TJSONObject);
var
  ClassInfo: TRTTIClassInfo;
  PropItem: PDeltaPropItem;
  PropValue: TJSONData;
  I: Integer;
begin
  if (Obj = nil) or (JsonData = nil) then Exit;

  ClassInfo := TRTTICache.GetClassProps(Obj.ClassType);
  for I := 0 to ClassInfo.PropCount - 1 do
  begin
    PropItem := @ClassInfo.Props[I];
    if not CanDeserializeProp(Obj, PropItem) then Continue;

    if JsonData.Find(PropItem^.Name, PropValue) or
       JsonData.Find(LowerCase(PropItem^.Name), PropValue) then
      AssignJsonValue(Obj, PropItem, PropValue);
  end;
end;

function Serialize(Obj: TObject): RawByteString;
var
  JsonData: TJSONObject;
begin
  if Obj = nil then
    Exit('{}');

  if Obj is TDeltaModel then
    Exit(TDeltaFastJsonStreamer.ModelToJson(TDeltaModel(Obj)));

  if Obj is TCustomDeltaModelList then
    Exit(TDeltaFastJsonStreamer.ListToJson(TCustomDeltaModelList(Obj)));

  JsonData := SerializeToJsonObj(Obj);
  try
    Result := JsonData.AsJSON;
  finally
    JsonData.Free;
  end;
end;

function SerializeToJsonObj(Obj: TObject): TJSONObject;
var
  JsonData: TJSONObject;
  JsonArr: TJSONArray;
  ClassInfo: TRTTIClassInfo;
  PropItem: PDeltaPropItem;
  PropInfo: PPropInfo;
  PropType: TTypeInfo;
  I, Item: Integer;
  NestedObj: TObject;
  ObjectItem: TObject;
  PropName: string;
  VariantVal: Variant;
begin
  if (not Assigned(Obj)) or (Obj = nil) then
    Exit(nil);

  JsonData := TJSONObject.Create;
  try
    ClassInfo := TRTTICache.GetClassProps(Obj.ClassType);
  for I := 0 to ClassInfo.PropCount - 1 do
  begin
    PropItem := @ClassInfo.Props[I];
    if not PropItem^.HasGetProc then Continue;

    PropInfo := PropItem^.PropInfo;
    PropType := PropInfo^.PropType^;
    PropName := PropItem^.Name;

      case PropType.Kind of
        tkInteger, tkInt64:
          JsonData.Add(PropName, GetOrdProp(Obj, PropInfo));

        tkString, tkLString, tkAString, tkWString, tkUString, tkChar, tkWChar:
          JsonData.Add(PropName, GetStrProp(Obj, PropInfo));

        tkBool:
          JsonData.Add(PropName, Boolean(GetOrdProp(Obj, PropInfo)));

        tkEnumeration:
          JsonData.Add(PropName, GetEnumName(PropInfo^.PropType, GetOrdProp(Obj, PropInfo)));

        tkFloat:
          JsonData.Add(PropName, TDeltaJSONFloat.Create(GetFloatProp(Obj, PropInfo)));

        tkVariant:
          JsonData.Add(PropName, VarToStr(GetVariantProp(Obj, PropInfo)));

        tkClass:
        begin
          NestedObj := GetObjectProp(Obj, PropInfo);

          if Assigned(NestedObj) then
          begin
            if NestedObj is TDeltaField then
            begin
              try
                if not (NestedObj as TDeltaField).Visible then
                  Continue;

                if NestedObj is TDFHasOne then
                begin
                  if Assigned((NestedObj as TDFHasOne).Model) then
                    JsonData.Add(PropName, SerializeToJsonObj((NestedObj as TDFHasOne).Model))
                  else
                    JsonData.Add(PropName, TJSONNull.Create);
                end
                else if NestedObj is TDFListBase then
                begin
                  // Lista escalar: array JSON real, não texto
                  if TDFListBase(NestedObj).IsNull then
                    JsonData.Add(PropName, TJSONArray.Create)
                  else
                    JsonData.Add(PropName, GetJSON(TDFListBase(NestedObj).AsJsonArray));
                end
                else if NestedObj is TDFHasMany then
                begin
                  JsonArr := TJSONArray.Create;
                  for Item := 0 to (NestedObj as TDFHasMany).Count - 1 do
                    JsonArr.Add(SerializeToJsonObj((NestedObj as TDFHasMany)[Item]));
                  JsonData.Add(PropName, JsonArr);
                end
                else if (NestedObj as TDeltaField).IsNull then
                begin
                  JsonData.Add(PropName, TJSONNull.Create);
                end
                else if (NestedObj is TDFDateRequired) or (NestedObj is TDFDateNull) or
                        (NestedObj is TDFTimeRequired) or (NestedObj is TDFTimeNull) or
                        (NestedObj is TDFDateTimeRequired) or (NestedObj is TDFDateTimeNull) then
                begin
                  JsonData.Add(PropName, (NestedObj as TDeltaField).AsString);
                end
                else
                begin
                  if not (NestedObj as TDeltaField).Visible then
                    Continue;

                  VariantVal := (NestedObj as TDeltaField).Value;
                  case (VarType(VariantVal) and varTypeMask) of
                    varInt64, varLongWord:
                      JsonData.Add(PropName, Int64(VariantVal));
                    varSmallint, varInteger, varShortInt, varByte, varWord:
                      if (NestedObj is TDFInt64Null) or (NestedObj is TDFInt64Required) then
                        JsonData.Add(PropName, Int64(VariantVal))
                      else
                        JsonData.Add(PropName, Integer(VariantVal));
                    varSingle, varDouble, varCurrency:
                      JsonData.Add(PropName, TDeltaJSONFloat.Create(Double(VariantVal)));
                    varUString, varString, varOleStr:
                      JsonData.Add(PropName, string(VariantVal));
                    varBoolean:
                      JsonData.Add(PropName, Boolean(VariantVal));
                    varNull, varEmpty:
                      JsonData.Add(PropName, TJSONNull.Create);
                  else
                    raise Exception.CreateFmt('Unsupported type for property "%s".', [PropName]);
                  end;
                end;
              except
                JsonData.Add(PropName, TJSONNull.Create);
              end;
            end
            else if NestedObj is TCustomDeltaModelList then
            begin
              JsonData.Add(PropInfo^.Name, (NestedObj as TCustomDeltaModelList).ToJsonObj);
            end
            else if NestedObj is TFPSList then
            begin
              JsonArr := TJSONArray.Create();
              JsonData.Add(PropInfo^.Name, JsonArr);

              for Item := 0 to Pred((NestedObj as TFPSList).Count) do
              begin
                ObjectItem := TObject(TFPSList(NestedObj).Items[Item]^);
                JsonArr.Add(SerializeToJsonObj(ObjectItem));
              end;
            end
            else
            begin
              JsonData.Add(PropInfo^.Name, SerializeToJsonObj(NestedObj));
            end;
          end
          else
          begin
            JsonData.Add(PropInfo^.Name, TJSONNull.Create);
          end;
        end;
      end;
    end;
    Result := JsonData;
  except
    JsonData.Free;
    raise;
  end;
end;

procedure ParseCSVLine(const Line: string; OutFields: TStrings; Delimiter: Char);
var
  P: PChar;
  InString: Boolean;
  CurrentField: string;
begin
  OutFields.Clear;
  if Line = '' then Exit;

  P := PChar(Line);
  InString := False;
  CurrentField := '';

  while P^ <> #0 do
  begin
    if P^ = '"' then
    begin
      if InString and ((P + 1)^ = '"') then
      begin
        CurrentField := CurrentField + '"';
        Inc(P);
      end
      else
        InString := not InString;
    end
    else if (P^ = Delimiter) and not InString then
    begin
      OutFields.Add(CurrentField);
      CurrentField := '';
    end
    else
      CurrentField := CurrentField + P^;

    Inc(P);
  end;
  OutFields.Add(CurrentField);
end;

function EscapeCSV(const Value: string; Delimiter: Char): string;
begin
  if (Pos(Delimiter, Value) > 0) or (Pos('"', Value) > 0) or
     (Pos(#13, Value) > 0) or (Pos(#10, Value) > 0) then
    Result := '"' + StringReplace(Value, '"', '""', [rfReplaceAll]) + '"'
  else
    Result := Value;
end;

function SerializeListToCSV(AList: TCustomDeltaModelList; ADelimiter: Char): string;
var
  SB: TStringBuilder;
  ClassInfo: TRTTIClassInfo;
  I, J: Integer;
  Obj: TObject;
  PropInfo: PPropInfo;
  PropName, StrValue: string;
  NestedObj: TObject;
  ValidProps: array of PPropInfo;
begin
  if AList.Count = 0 then Exit('');

  Obj := AList.GetItemObj(0);

  ClassInfo := TRTTICache.GetClassProps(Obj.ClassType);
  SB := TStringBuilder.Create;
  try
    SetLength(ValidProps, 0);

    for I := 0 to ClassInfo.PropCount - 1 do
    begin
      PropInfo := ClassInfo.Props[I].PropInfo;
      if not ClassInfo.Props[I].HasGetProc then Continue;

      if ClassInfo.Props[I].IsClass then
      begin
        if not ClassInfo.Props[I].IsDeltaField then
          Continue;
      end;

      SetLength(ValidProps, Length(ValidProps) + 1);
      ValidProps[High(ValidProps)] := PropInfo;

      if High(ValidProps) > 0 then
        SB.Append(ADelimiter);

      SB.Append(EscapeCSV(PropInfo^.Name, ADelimiter));
    end;
    SB.AppendLine;

    for J := 0 to AList.Count - 1 do
    begin
      Obj := AList.GetItemObj(J);

      for I := 0 to High(ValidProps) do
      begin
        if I > 0 then SB.Append(ADelimiter);

        PropInfo := ValidProps[I];
        StrValue := '';

        case PropInfo^.PropType^.Kind of
          tkString, tkLString, tkAString, tkWString, tkUString:
            StrValue := GetStrProp(Obj, PropInfo);
          tkInteger, tkInt64:
            StrValue := IntToStr(GetOrdProp(Obj, PropInfo));
          tkFloat:
            StrValue := FloatToStr(GetFloatProp(Obj, PropInfo));
          tkBool:
            StrValue := BoolToStr(Boolean(GetOrdProp(Obj, PropInfo)), 'true', 'false');
          tkEnumeration:
            StrValue := GetEnumName(PropInfo^.PropType, GetOrdProp(Obj, PropInfo));
          tkClass:
          begin
            NestedObj := GetObjectProp(Obj, PropInfo);
            if (NestedObj <> nil) and (NestedObj is TDeltaField) then
            begin
              if not (NestedObj as TDeltaField).IsNull then
                StrValue := (NestedObj as TDeltaField).AsString;
            end;
          end;
        end;

        SB.Append(EscapeCSV(StrValue, ADelimiter));
      end;
      SB.AppendLine;
    end;

    Result := SB.ToString;
  finally
    SB.Free;
  end;
end;

procedure DeserializeCSVToList(AList: TCustomDeltaModelList; const ACSVString: string; ADelimiter: Char);
var
  Lines, Fields: TStringList;
  I, Col: Integer;
  Obj: TObject;
  ModelClass: TClass;
  PropInfo: PPropInfo;
  PropMap: array of PPropInfo;
  StrValue: string;
  NestedObj: TObject;
begin
  if ACSVString.Trim.IsEmpty then Exit;

  ModelClass := AList.GetModelClass;
  if ModelClass = nil then Exit;

  Lines := TStringList.Create;
  Fields := TStringList.Create;
  try
    Lines.Text := ACSVString;
    if Lines.Count < 2 then Exit;

    ParseCSVLine(Lines[0], Fields, ADelimiter);
    SetLength(PropMap, Fields.Count);
    for Col := 0 to Fields.Count - 1 do
    begin
      PropInfo := GetPropInfo(ModelClass, Fields[Col]);
      if (PropInfo <> nil) and (PropInfo^.SetProc <> nil) then
        PropMap[Col] := PropInfo
      else
        PropMap[Col] := nil;
    end;

    AList.ClearList;

    for I := 1 to Lines.Count - 1 do
    begin
      if Lines[I].Trim.IsEmpty then Continue;

      ParseCSVLine(Lines[I], Fields, ADelimiter);

      Obj := AList.NewItem;
      AList.AddObj(Obj);

      for Col := 0 to Fields.Count - 1 do
      begin
        if Col > High(PropMap) then Break;

        PropInfo := PropMap[Col];
        if PropInfo = nil then Continue;

        StrValue := Fields[Col];
        if StrValue = '' then Continue;

        case PropInfo^.PropType^.Kind of
          tkString, tkLString, tkAString, tkWString, tkUString:
            SetStrProp(Obj, PropInfo, StrValue);
          tkInteger, tkInt64:
            SetOrdProp(Obj, PropInfo, StrToIntDef(StrValue, 0));
          tkFloat:
            SetFloatProp(Obj, PropInfo, StrToFloatDef(StrValue, 0));
          tkBool:
            SetOrdProp(Obj, PropInfo, Ord(SameText(StrValue, 'true') or SameText(StrValue, '1') or SameText(StrValue, 't')));
          tkEnumeration:
            SetOrdProp(Obj, PropInfo, GetEnumValue(PropInfo^.PropType, StrValue));
          tkClass:
          begin
            NestedObj := GetObjectProp(Obj, PropInfo);
            if (NestedObj <> nil) and (NestedObj is TDeltaField) then
            begin
               if (NestedObj is TDFDateRequired) or (NestedObj is TDFDateNull) or
                  (NestedObj is TDFDateTimeRequired) or (NestedObj is TDFDateTimeNull) then
                 DateTimeToField(NestedObj as TDeltaField, StrValue)
               else if (NestedObj is TDFIntNull) or (NestedObj is TDFIntRequired) then
                 (NestedObj as TDeltaField).Value := StrToIntDef(StrValue, 0)
               else if (NestedObj is TDFInt64Null) or (NestedObj is TDFInt64Required) then
                 (NestedObj as TDeltaField).Value := StrToInt64Def(StrValue, 0)
               else if (NestedObj is TDFDoubleNull) or (NestedObj is TDFDoubleRequired) or
                       (NestedObj is TDFCurrencyNull) or (NestedObj is TDFCurrencyRequired) then
                 (NestedObj as TDeltaField).Value := StrToFloatDef(StrValue, 0)
               else if (NestedObj is TDFBooleanRequired) or (NestedObj is TDFBooleanNull) then
                 (NestedObj as TDeltaField).Value := (SameText(StrValue, 'T') or SameText(StrValue, 'true') or (StrValue = '1'))
               else
                 (NestedObj as TDeltaField).Value := StrValue;
            end;
          end;
        end;
      end;
    end;
  finally
    Lines.Free;
    Fields.Free;
  end;
end;

procedure CopyObject(AFrom, ATo: TObject);
var
  ClassInfoFrom, ClassInfoTo: TRTTIClassInfo;
  PropItemFrom, PropItemTo: PDeltaPropItem;
  I, K: Integer;
  ChildObj: TObject;
  PropInfoFrom, PropInfoTo: PPropInfo;
  ObjFrom, ObjTo: TObject;
begin
  if (AFrom = nil) or (ATo = nil) then Exit;

  ClassInfoFrom := TRTTICache.GetClassProps(AFrom.ClassType);

  if AFrom.ClassType = ATo.ClassType then
  begin
    for I := 0 to ClassInfoFrom.PropCount - 1 do
    begin
      PropItemFrom := @ClassInfoFrom.Props[I];
      if (not PropItemFrom^.HasGetProc) or (not PropItemFrom^.HasSetProc) then
        Continue;

      PropInfoFrom := PropItemFrom^.PropInfo;

      case PropItemFrom^.PropKind of
        tkInteger, tkInt64, tkBool, tkEnumeration:
          SetOrdProp(ATo, PropInfoFrom, GetOrdProp(AFrom, PropInfoFrom));

        tkString, tkWString, tkLString, tkAString, tkChar, tkWChar, tkUnicodeString:
          SetStrProp(ATo, PropInfoFrom, GetStrProp(AFrom, PropInfoFrom));

        tkFloat:
          SetFloatProp(ATo, PropInfoFrom, GetFloatProp(AFrom, PropInfoFrom));

        tkVariant:
          SetVariantProp(ATo, PropInfoFrom, GetVariantProp(AFrom, PropInfoFrom));

        tkClass:
        begin
          ObjFrom := GetObjectProp(AFrom, PropInfoFrom);
          ObjTo   := GetObjectProp(ATo, PropInfoFrom);

          if (ObjFrom = nil) or (ObjTo = nil) then Continue;

          if ObjFrom is TDeltaField then
          begin
            if (ObjFrom as TDeltaField).Visible then
            begin
              if (ObjFrom is TDFHasOne) and (ObjTo is TDFHasOne) then
              begin
                if (ObjFrom as TDFHasOne).Model <> nil then
                begin
                  if (ObjTo as TDFHasOne).Model = nil then
                  begin
                    if (ObjTo as TDFHasOne).RelationClass <> nil then
                      (ObjTo as TDFHasOne).Model := CreateModelInstance((ObjTo as TDFHasOne).RelationClass);
                  end;
                  if (ObjTo as TDFHasOne).Model <> nil then
                    CopyObject((ObjFrom as TDFHasOne).Model, (ObjTo as TDFHasOne).Model);
                end
                else
                  (ObjTo as TDFHasOne).Clear;
              end
              else if (ObjFrom is TDFHasMany) and (ObjTo is TDFHasMany) then
              begin
                (ObjTo as TDFHasMany).Clear;
                if (ObjTo as TDFHasMany).RelationClass <> nil then
                begin
                  for K := 0 to (ObjFrom as TDFHasMany).Count - 1 do
                  begin
                    ChildObj := CreateModelInstance((ObjTo as TDFHasMany).RelationClass);
                    CopyObject((ObjFrom as TDFHasMany)[K], ChildObj);
                    (ObjTo as TDFHasMany).Add(ChildObj);
                  end;
                end;
              end
              else
                (ObjTo as TDeltaField).Value := (ObjFrom as TDeltaField).Value;
            end;
          end
          else
            CopyObject(ObjFrom, ObjTo);
        end;
      end;
    end;
  end
  else
  begin
    ClassInfoTo := TRTTICache.GetClassProps(ATo.ClassType);
    for I := 0 to ClassInfoFrom.PropCount - 1 do
    begin
      PropItemFrom := @ClassInfoFrom.Props[I];
      if not PropItemFrom^.HasGetProc then Continue;

      PropItemTo := ClassInfoTo.FindProp(PropItemFrom^.Name);
      if (PropItemTo = nil) or (not PropItemTo^.HasSetProc) then Continue;
      if PropItemFrom^.PropKind <> PropItemTo^.PropKind then Continue;

      PropInfoFrom := PropItemFrom^.PropInfo;
      PropInfoTo := PropItemTo^.PropInfo;

      case PropItemFrom^.PropKind of
        tkInteger, tkInt64, tkBool, tkEnumeration:
          SetOrdProp(ATo, PropInfoTo, GetOrdProp(AFrom, PropInfoFrom));

        tkString, tkWString, tkLString, tkAString, tkChar, tkWChar, tkUnicodeString:
          SetStrProp(ATo, PropInfoTo, GetStrProp(AFrom, PropInfoFrom));

        tkFloat:
          SetFloatProp(ATo, PropInfoTo, GetFloatProp(AFrom, PropInfoFrom));

        tkVariant:
          SetVariantProp(ATo, PropInfoTo, GetVariantProp(AFrom, PropInfoFrom));

        tkClass:
        begin
          ObjFrom := GetObjectProp(AFrom, PropInfoFrom);
          ObjTo   := GetObjectProp(ATo, PropInfoTo);

          if (ObjFrom = nil) or (ObjTo = nil) then Continue;

          if ObjFrom is TDeltaField then
          begin
            if (ObjFrom as TDeltaField).Visible then
            begin
              if (ObjFrom is TDFHasOne) and (ObjTo is TDFHasOne) then
              begin
                if (ObjFrom as TDFHasOne).Model <> nil then
                begin
                  if (ObjTo as TDFHasOne).Model = nil then
                  begin
                    if (ObjTo as TDFHasOne).RelationClass <> nil then
                      (ObjTo as TDFHasOne).Model := CreateModelInstance((ObjTo as TDFHasOne).RelationClass);
                  end;
                  if (ObjTo as TDFHasOne).Model <> nil then
                    CopyObject((ObjFrom as TDFHasOne).Model, (ObjTo as TDFHasOne).Model);
                end
                else
                  (ObjTo as TDFHasOne).Clear;
              end
              else if (ObjFrom is TDFHasMany) and (ObjTo is TDFHasMany) then
              begin
                (ObjTo as TDFHasMany).Clear;
                if (ObjTo as TDFHasMany).RelationClass <> nil then
                begin
                  for K := 0 to (ObjFrom as TDFHasMany).Count - 1 do
                  begin
                    ChildObj := CreateModelInstance((ObjTo as TDFHasMany).RelationClass);
                    CopyObject((ObjFrom as TDFHasMany)[K], ChildObj);
                    (ObjTo as TDFHasMany).Add(ChildObj);
                  end;
                end;
              end
              else
                (ObjTo as TDeltaField).Value := (ObjFrom as TDeltaField).Value;
            end;
          end
          else
            CopyObject(ObjFrom, ObjTo);
        end;
      end;
    end;
  end;
end;

end.
