unit DeltaAPISchema;

{$mode ObjFPC}{$H+}

interface

uses
  classes, sysutils, fpjson, jsonparser, TypInfo, Variants, fgl,
  DeltaModel.Fields, DeltaModel.List;

function GenerateSchema(Obj: TObject; AddExamples: Boolean = False; IsArray: Boolean = False): TJSONObject;
function GenerateSchemaStr(Obj: TObject; AddExamples: Boolean = False; IsArray: Boolean = False): string;
function GeneratePaginatedSchema(Obj: TObject; AddExamples: Boolean = False): TJSONObject;
function GeneratePaginatedSchemaStr(Obj: TObject; AddExamples: Boolean = False): string;

function GenerateSchemaRef(const AModelName: string): TJSONObject;
function GenerateSchemaRefStr(const AModelName: string): string;
function GenerateSchemaRefArray(const AModelName: string): TJSONObject;
function GenerateSchemaRefArrayStr(const AModelName: string): string;
function GeneratePaginatedSchemaRef(const AModelName: string): TJSONObject;
function GeneratePaginatedSchemaRefStr(const AModelName: string): string;

implementation

uses
  DeltaModel, DeltaModel.ApiDoc;

type
  { fpjson serializa floats com Str() (notacao cientifica para valores pequenos,
    ex.: 1.0E-004). Esta subclasse emite o numero em decimal fixo, sem expoente. }
  TJSONDecimalFixo = class(TJSONFloatNumber)
  protected
    function GetAsJSON: TJSONStringType; override;
  end;

function TJSONDecimalFixo.GetAsJSON: TJSONStringType;
begin
  Result := DeltaFormatFloatFixed(AsFloat, 4);
end;

{ Esquema dos itens de uma lista escalar: { "type": ..., "format": ... } }
function ListItemsSchema(AField: TDFListBase): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.Add('type', AField.ItemSwaggerType);
  if AField.ItemSwaggerFormat <> '' then
    Result.Add('format', AField.ItemSwaggerFormat);
end;

{ Emits the example with the JSON type declared for the field, so numbers and
  booleans are not rendered as strings (e.g. "example": 12.5, not "12.5"). }
procedure AddDeltaFieldExample(ASchemaObj: TJSONObject; AField: TDeltaField);
var
  DataType: string;
begin
  // Listas não têm exemplo escalar: o contrato já descreve os itens
  if AField is TDFListBase then
    Exit;
  DataType := AField.SwaggerDataType;
  try
    if DataType = 'integer' then
      ASchemaObj.Add('example', AField.AsLargeInt)
    else if DataType = 'number' then
      ASchemaObj.Add('example', AField.AsFloat)
    else if DataType = 'boolean' then
      ASchemaObj.Add('example', AField.AsBoolean)
    else
      ASchemaObj.Add('example', AField.AsString);
  except
    on EConvertError do
      ASchemaObj.Add('example', AField.AsString);
    on EVariantError do
      ASchemaObj.Add('example', AField.AsString);
  end;
end;

{ Applies TDeltaModel.DescribeApiSchema to an object schema built by GenerateSchema. }
procedure ApplyApiDoc(Obj: TObject; ASchema: TJSONObject);
var
  Doc: TDeltaApiDoc;
  FieldDoc: TDeltaApiFieldDoc;
  Props: TJSONObject;
  PropSchema: TJSONData;
  EnumArr: TJSONArray;
  I, J, K: Integer;
begin
  if not (Obj is TDeltaModel) then
    Exit;

  Doc := TDeltaApiDoc.Create;
  try
    TDeltaModelClass(Obj.ClassType).DescribeApiSchema(Doc);

    if Doc.DescriptionText <> '' then
    begin
      ASchema.Delete('description');
      ASchema.Add('description', Doc.DescriptionText);
    end;

    if Doc.FieldCount = 0 then
      Exit;

    Props := ASchema.Objects['properties'];
    for I := 0 to Doc.FieldCount - 1 do
    begin
      FieldDoc := Doc[I];
      J := Props.IndexOfName(FieldDoc.PropName, True);
      if J < 0 then
        Continue; { unknown or hidden property: documentation never breaks the schema }

      PropSchema := Props.Items[J];
      if PropSchema.JSONType <> jtObject then
        Continue;

      if FieldDoc.DescriptionText <> '' then
      begin
        TJSONObject(PropSchema).Delete('description');
        TJSONObject(PropSchema).Add('description', FieldDoc.DescriptionText);
      end;

      if Length(FieldDoc.EnumValues) > 0 then
      begin
        TJSONObject(PropSchema).Delete('enum');
        EnumArr := TJSONArray.Create;
        for K := 0 to High(FieldDoc.EnumValues) do
          EnumArr.Add(FieldDoc.EnumValues[K]);
        TJSONObject(PropSchema).Add('enum', EnumArr);
      end;
    end;
  finally
    Doc.Free;
  end;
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

function GenerateSchema(Obj: TObject; AddExamples: Boolean; IsArray: Boolean): TJSONObject;
var
  JsonData: TJSONObject;
  JsonArray: TJSONObject;
  PropList: PPropList;
  PropInfo: PPropInfo;
  I, PropCount: integer;
  NestedObj: TObject;
  NestedSchema: TJSONObject;
  PropsData: TJSONData;
  PropName: string;
  SchemaObj: TJSONObject;
  PropValue: Variant;
  ListObj: TFPSList;
  FirstItem: TObject;
  SwaggerFmt: string;
begin
  if not Assigned(Obj) then Exit(nil);

  JsonData := TJSONObject.Create;

  JsonData.Add('type', 'object');
  JsonData.Add('properties', TJSONObject.Create);

  PropCount := GetPropList(Obj.ClassInfo, tkProperties, nil);
  GetMem(PropList, PropCount * SizeOf(Pointer));
  try
    GetPropList(Obj.ClassInfo, tkProperties, PropList, False);
    for I := 0 to PropCount - 1 do
    begin
      PropInfo := PropList^[I];
      PropName := PropInfo^.Name;
      PropValue := GetPropValue(Obj, PropName, False);

      SchemaObj := TJSONObject.Create;
      case PropInfo^.PropType^.Kind of
        tkInteger:
          begin
            SchemaObj.Add('type', 'integer');
            if AddExamples then
              SchemaObj.Add('example', Integer(PropValue));
          end;
        tkChar, tkWChar, tkString, tkLString, tkAString, tkWString, tkUString:
          begin
            SchemaObj.Add('type', 'string');
            if AddExamples then
              SchemaObj.Add('example', string(PropValue));
          end;
        tkBool:
          begin
            SchemaObj.Add('type', 'boolean');
            if AddExamples then
              SchemaObj.Add('example', Boolean(PropValue));
          end;
        tkInt64:
          begin
            SchemaObj.Add('type', 'integer');
            SchemaObj.Add('format', 'int64');
            if AddExamples then
              SchemaObj.Add('example', Int64(PropValue));
          end;
        tkEnumeration:
          begin
            SchemaObj.Add('type', 'string');
            if AddExamples then
              SchemaObj.Add('example', GetEnumName(PropInfo^.PropType, Integer(PropValue)));
          end;
        tkFloat:
          begin
            SchemaObj.Add('type', 'number');
            SchemaObj.Add('format', 'double');
            if AddExamples then
              SchemaObj.Add('example', Double(PropValue));
          end;
        tkVariant:
          begin
            SchemaObj.Add('type', 'string');
            if AddExamples then
              SchemaObj.Add('example', VarToStr(PropValue));
          end;
        tkClass:
          begin
            NestedObj := GetObjectProp(Obj, PropInfo^.Name);
            if Assigned(NestedObj) then
            begin
              if (NestedObj is TDeltaField) then
              begin
                if not (NestedObj as TDeltaField).Visible then
                begin
                  SchemaObj.Free;
                  Continue;
                end;

                if NestedObj is TDFHasOne then
                begin
                  SchemaObj.Add('type', 'object');
                  if ((NestedObj as TDFHasOne).RelationClass <> nil) and
                     (NestedObj as TDFHasOne).RelationClass.InheritsFrom(TObject) then
                  begin
                    FirstItem := CreateModelInstance((NestedObj as TDFHasOne).RelationClass);
                    try
                      NestedSchema := GenerateSchema(FirstItem, AddExamples, False);
                      try
                        PropsData := NestedSchema.Extract('properties');
                        if Assigned(PropsData) then
                          SchemaObj.Add('properties', PropsData)
                        else
                          SchemaObj.Add('properties', TJSONObject.Create);
                      finally
                        NestedSchema.Free;
                      end;
                    finally
                      FirstItem.Free;
                    end;
                  end
                  else
                    SchemaObj.Add('properties', TJSONObject.Create);
                end
                else if NestedObj is TDFListBase then
                begin
                  SchemaObj.Add('type', 'array');
                  SchemaObj.Add('items', ListItemsSchema(TDFListBase(NestedObj)));
                end
                else
                begin
                  SchemaObj.Add('type', (NestedObj as TDeltaField).SwaggerDataType);

                  // Add format when available
                  SwaggerFmt := (NestedObj as TDeltaField).SwaggerFormat;
                  if not SwaggerFmt.IsEmpty then
                    SchemaObj.Add('format', SwaggerFmt);

                  // Moeda tem escala 4 (DECIMAL(18,4)): passo minimo 0.0001 no contrato
                  if (NestedObj is TDFCurrencyNull) or (NestedObj is TDFCurrencyRequired) then
                    SchemaObj.Add('multipleOf', TJSONDecimalFixo.Create(0.0001));

                  // Add nullable for optional fields
                  if NestedObj is TDeltaFieldNullable then
                  begin
                    {$IF FPC_FULLVERSION >= 30200}
                    SchemaObj.Add('nullable', True);
                    {$ENDIF}
                  end;

                  if AddExamples and not (NestedObj as TDeltaField).IsNull then
                    AddDeltaFieldExample(SchemaObj, NestedObj as TDeltaField);
                end;
              end
              else
              if NestedObj is TCustomDeltaModelList then
              begin
                SchemaObj.Add('type', 'array');
                if ((NestedObj as TCustomDeltaModelList).Count > 0) and
                   Assigned((NestedObj as TCustomDeltaModelList).GetItemObj(0)) then
                begin
                  SchemaObj.Add('items', GenerateSchema((NestedObj as TCustomDeltaModelList).GetItemObj(0), AddExamples, False));
                end
                else if (NestedObj as TCustomDeltaModelList).GetModelClass <> nil then
                begin
                  FirstItem := CreateModelInstance((NestedObj as TCustomDeltaModelList).GetModelClass);
                  try
                    SchemaObj.Add('items', GenerateSchema(FirstItem, AddExamples, False));
                  finally
                    FirstItem.Free;
                  end;
                end
                else
                  SchemaObj.Add('items', TJSONObject.Create);
              end
              else
              if NestedObj is TFPSList then
              begin
                SchemaObj.Add('type', 'array');
                ListObj := TFPSList(NestedObj);
                if ListObj.Count > 0 then
                begin
                  FirstItem := TObject(ListObj.Items[0]^);
                  if Assigned(FirstItem) then
                    SchemaObj.Add('items', GenerateSchema(FirstItem, AddExamples, False))
                  else
                    SchemaObj.Add('items', TJSONObject.Create);
                end
                else
                  SchemaObj.Add('items', TJSONObject.Create);
              end
              else
              begin
                SchemaObj.Add('type', 'object');
                NestedSchema := GenerateSchema(NestedObj, AddExamples, False);
                try
                  PropsData := NestedSchema.Extract('properties');
                  if Assigned(PropsData) then
                    SchemaObj.Add('properties', PropsData)
                  else
                    SchemaObj.Add('properties', TJSONObject.Create);
                finally
                  NestedSchema.Free;
                end;
              end;
            end
            else
              SchemaObj.Add('type', 'null');
          end;
      end;

      TJSONObject(JsonData.Objects['properties']).Add(PropName, SchemaObj);
    end;
    ApplyApiDoc(Obj, JsonData);
    Result := JsonData;

    if IsArray then
    begin
      JsonArray := TJSONObject.Create;
      JsonArray.Add('type', 'array');
      JsonArray.Add('items', JsonData);
      Result := JsonArray;
    end;
  finally
    FreeMem(PropList, PropCount * SizeOf(Pointer));
  end;
end;


function GenerateSchemaStr(Obj: TObject; AddExamples: Boolean; IsArray: Boolean
  ): string;
var
  Json: TJSONObject;
begin
  Json := GenerateSchema(Obj, AddExamples, IsArray);
  try
    Result := Json.AsJSON;
  finally
    Json.Free;
  end;
end;

function GeneratePaginatedSchema(Obj: TObject; AddExamples: Boolean): TJSONObject;
var
  RootObj, PropsObj, ItemsArray, ItemSchema: TJSONObject;
  TotalProp, PageProp, PageSizeProp, TotalPagesProp: TJSONObject;
begin
  RootObj := TJSONObject.Create;
  RootObj.Add('type', 'object');

  PropsObj := TJSONObject.Create;

  // 1. items (generic list)
  ItemSchema := GenerateSchema(Obj, AddExamples, False);
  if not Assigned(ItemSchema) then
    ItemSchema := TJSONObject.Create;

  ItemsArray := TJSONObject.Create;
  ItemsArray.Add('type', 'array');
  ItemsArray.Add('items', ItemSchema);
  PropsObj.Add('items', ItemsArray);

  // 2. page (integer)
  PageProp := TJSONObject.Create;
  PageProp.Add('type', 'integer');
  if AddExamples then PageProp.Add('example', 1);
  PropsObj.Add('page', PageProp);

  // 3. page_size (integer)
  PageSizeProp := TJSONObject.Create;
  PageSizeProp.Add('type', 'integer');
  if AddExamples then PageSizeProp.Add('example', 20);
  PropsObj.Add('page_size', PageSizeProp);

  // 4. total_records (integer)
  TotalProp := TJSONObject.Create;
  TotalProp.Add('type', 'integer');
  TotalProp.Add('format', 'int64');
  if AddExamples then TotalProp.Add('example', 100);
  PropsObj.Add('total_records', TotalProp);

  // 5. total_pages (integer)
  TotalPagesProp := TJSONObject.Create;
  TotalPagesProp.Add('type', 'integer');
  if AddExamples then TotalPagesProp.Add('example', 5);
  PropsObj.Add('total_pages', TotalPagesProp);

  RootObj.Add('properties', PropsObj);
  Result := RootObj;
end;

function GeneratePaginatedSchemaStr(Obj: TObject; AddExamples: Boolean): string;
var
  Json: TJSONObject;
begin
  Json := GeneratePaginatedSchema(Obj, AddExamples);
  try
    Result := Json.AsJSON;
  finally
    Json.Free;
  end;
end;

function GenerateSchemaRef(const AModelName: string): TJSONObject;
var
  CleanName: string;
begin
  CleanName := Trim(AModelName);
  if CleanName.StartsWith('#/components/schemas/') then
    CleanName := Copy(CleanName, 22, MaxInt);
  Result := TJSONObject.Create;
  Result.Add('$ref', '#/components/schemas/' + CleanName);
end;

function GenerateSchemaRefStr(const AModelName: string): string;
var
  Json: TJSONObject;
begin
  Json := GenerateSchemaRef(AModelName);
  try
    Result := Json.AsJSON;
  finally
    Json.Free;
  end;
end;

function GenerateSchemaRefArray(const AModelName: string): TJSONObject;
begin
  Result := TJSONObject.Create;
  Result.Add('type', 'array');
  Result.Add('items', GenerateSchemaRef(AModelName));
end;

function GenerateSchemaRefArrayStr(const AModelName: string): string;
var
  Json: TJSONObject;
begin
  Json := GenerateSchemaRefArray(AModelName);
  try
    Result := Json.AsJSON;
  finally
    Json.Free;
  end;
end;

function GeneratePaginatedSchemaRef(const AModelName: string): TJSONObject;
var
  RootObj, PropsObj, ItemsArray: TJSONObject;
  TotalProp, PageProp, PageSizeProp, TotalPagesProp: TJSONObject;
begin
  RootObj := TJSONObject.Create;
  RootObj.Add('type', 'object');

  PropsObj := TJSONObject.Create;

  ItemsArray := TJSONObject.Create;
  ItemsArray.Add('type', 'array');
  ItemsArray.Add('items', GenerateSchemaRef(AModelName));
  PropsObj.Add('items', ItemsArray);

  PageProp := TJSONObject.Create;
  PageProp.Add('type', 'integer');
  PageProp.Add('example', 1);
  PropsObj.Add('page', PageProp);

  PageSizeProp := TJSONObject.Create;
  PageSizeProp.Add('type', 'integer');
  PageSizeProp.Add('example', 20);
  PropsObj.Add('page_size', PageSizeProp);

  TotalProp := TJSONObject.Create;
  TotalProp.Add('type', 'integer');
  TotalProp.Add('format', 'int64');
  TotalProp.Add('example', 100);
  PropsObj.Add('total_records', TotalProp);

  TotalPagesProp := TJSONObject.Create;
  TotalPagesProp.Add('type', 'integer');
  TotalPagesProp.Add('example', 5);
  PropsObj.Add('total_pages', TotalPagesProp);

  RootObj.Add('properties', PropsObj);
  Result := RootObj;
end;

function GeneratePaginatedSchemaRefStr(const AModelName: string): string;
var
  Json: TJSONObject;
begin
  Json := GeneratePaginatedSchemaRef(AModelName);
  try
    Result := Json.AsJSON;
  finally
    Json.Free;
  end;
end;

end.
