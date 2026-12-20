unit DeltaModel.DateISO;

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

uses
  SysUtils, DateUtils;

const
  GMT3_OFFSET_MINUTES = -180; // -03:00 em minutos

type
  { TDataISO - Value Object canônico para datas simples (YYYY-MM-DD) }
  TDataISO = record
  public
    class function FormatDate(const ADate: TDateTime): string; static;
    class function TryParse(const AStr: string; out ADate: TDateTime): Boolean; static;
  end;

  { TDataHoraISO - Value Object canônico para timestamps (YYYY-MM-DDTHH:NN:SS-03:00) }
  TDataHoraISO = record
  public
    class function FormatDateTime(const ADateTime: TDateTime): string; static;
    class function TryParse(const AStr: string; out ADateTime: TDateTime): Boolean; static;
  end;

implementation

function TryParseTwoDigits(const S: string; StartIdx: Integer; out Val: Integer): Boolean;
begin
  Result := False;
  if (StartIdx + 1 > Length(S)) then Exit;
  if not (S[StartIdx] in ['0'..'9']) or not (S[StartIdx + 1] in ['0'..'9']) then Exit;
  Val := (Ord(S[StartIdx]) - Ord('0')) * 10 + (Ord(S[StartIdx + 1]) - Ord('0'));
  Result := True;
end;

function TryParseFourDigits(const S: string; StartIdx: Integer; out Val: Integer): Boolean;
var
  H, L: Integer;
begin
  Result := False;
  if not TryParseTwoDigits(S, StartIdx, H) then Exit;
  if not TryParseTwoDigits(S, StartIdx + 2, L) then Exit;
  Val := H * 100 + L;
  Result := True;
end;

{ TDataISO }

class function TDataISO.FormatDate(const ADate: TDateTime): string;
begin
  if ADate = 0 then
    Result := ''
  else
    Result := SysUtils.FormatDateTime('yyyy-mm-dd', ADate);
end;

class function TDataISO.TryParse(const AStr: string; out ADate: TDateTime): Boolean;
var
  S: string;
  Y, M, D: Integer;
  DT: TDateTime;
begin
  ADate := 0;
  S := Trim(AStr);
  if S = '' then Exit(False);

  // Caso exato YYYY-MM-DD
  if Length(S) = 10 then
  begin
    if (S[5] <> '-') or (S[8] <> '-') then Exit(False);
    if not TryParseFourDigits(S, 1, Y) then Exit(False);
    if not TryParseTwoDigits(S, 6, M) then Exit(False);
    if not TryParseTwoDigits(S, 9, D) then Exit(False);
    Result := TryEncodeDate(Y, M, D, ADate);
    Exit;
  end;

  // Caso ISO-8601 completo: converte para GMT-3 e extrai apenas a data
  if TDataHoraISO.TryParse(S, DT) then
  begin
    ADate := DateOf(DT);
    Result := True;
  end
  else
    Result := False;
end;

{ TDataHoraISO }

class function TDataHoraISO.FormatDateTime(const ADateTime: TDateTime): string;
begin
  if ADateTime = 0 then
    Result := ''
  else
    Result := SysUtils.FormatDateTime('yyyy-mm-dd"T"hh:nn:ss"-03:00"', ADateTime);
end;

class function TDataHoraISO.TryParse(const AStr: string; out ADateTime: TDateTime): Boolean;
var
  S, TzPart: string;
  Y, M, D, H, N, Sec: Integer;
  BaseDT: TDateTime;
  Idx, TzSign, TzH, TzM, SourceOffsetMin, DeltaMin: Integer;
begin
  ADateTime := 0;
  S := Trim(AStr);
  if S = '' then Exit(False);

  // YYYY-MM-DD (meia-noite GMT-3)
  if Length(S) = 10 then
  begin
    if (S[5] <> '-') or (S[8] <> '-') then Exit(False);
    if not TryParseFourDigits(S, 1, Y) then Exit(False);
    if not TryParseTwoDigits(S, 6, M) then Exit(False);
    if not TryParseTwoDigits(S, 9, D) then Exit(False);
    Result := TryEncodeDate(Y, M, D, ADateTime);
    Exit;
  end;

  // Mínimo YYYY-MM-DDTHH:NN:SS (19 chars)
  if Length(S) < 19 then Exit(False);
  if (S[5] <> '-') or (S[8] <> '-') then Exit(False);
  if not (S[11] in ['T', 't', ' ']) then Exit(False);
  if (S[14] <> ':') or (S[17] <> ':') then Exit(False);

  if not TryParseFourDigits(S, 1, Y) then Exit(False);
  if not TryParseTwoDigits(S, 6, M) then Exit(False);
  if not TryParseTwoDigits(S, 9, D) then Exit(False);
  if not TryParseTwoDigits(S, 12, H) then Exit(False);
  if not TryParseTwoDigits(S, 15, N) then Exit(False);
  if not TryParseTwoDigits(S, 18, Sec) then Exit(False);

  if not TryEncodeDateTime(Y, M, D, H, N, Sec, 0, BaseDT) then Exit(False);

  // Avança além de frações de segundo (.sss) se houver
  Idx := 20;
  if (Idx <= Length(S)) and (S[Idx] = '.') then
  begin
    Inc(Idx);
    if (Idx > Length(S)) or not (S[Idx] in ['0'..'9']) then Exit(False);
    while (Idx <= Length(S)) and (S[Idx] in ['0'..'9']) do
      Inc(Idx);
  end;

  // Sem sufixo de timezone: assume hora local GMT-3
  if Idx > Length(S) then
  begin
    ADateTime := BaseDT;
    Exit(True);
  end;

  TzPart := Copy(S, Idx, Length(S) - Idx + 1);
  if (TzPart = 'Z') or (TzPart = 'z') then
  begin
    // UTC -> GMT-3 (-180 min)
    ADateTime := IncMinute(BaseDT, GMT3_OFFSET_MINUTES);
    Exit(True);
  end;

  if (TzPart[1] = '+') or (TzPart[1] = '-') then
  begin
    if TzPart[1] = '+' then TzSign := 1 else TzSign := -1;
    if (Length(TzPart) = 6) and (TzPart[4] = ':') then
    begin
      if not TryParseTwoDigits(TzPart, 2, TzH) then Exit(False);
      if not TryParseTwoDigits(TzPart, 5, TzM) then Exit(False);
    end
    else if Length(TzPart) = 5 then
    begin
      if not TryParseTwoDigits(TzPart, 2, TzH) then Exit(False);
      if not TryParseTwoDigits(TzPart, 4, TzM) then Exit(False);
    end
    else
      Exit(False);

    if (TzH > 23) or (TzM > 59) then Exit(False);
    SourceOffsetMin := TzSign * (TzH * 60 + TzM);
    DeltaMin := GMT3_OFFSET_MINUTES - SourceOffsetMin;
    ADateTime := IncMinute(BaseDT, DeltaMin);
    Exit(True);
  end;

  Result := False;
end;

end.
