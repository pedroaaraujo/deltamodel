unit DeltaModel.ORM.Profile;

{$mode ObjFPC}{$H+}

{ Perfil opcional de SQL: conta e cronometra cada instrucao por fase.
  Ligado apenas quando a variavel de ambiente DELTAMODEL_PROFILE=1 (ou
  EnableProfile). Desligado, o custo e uma checagem de booleano. }

interface

uses
  Classes, SysUtils;

procedure EnableProfile(AValue: Boolean);
function ProfileEnabled: Boolean;
{ Troca a fase corrente; o tempo decorrido da fase anterior fica registrado. }
procedure ProfilePhase(const AName: string);
procedure ProfileBegin(out AStart: QWord);
procedure ProfileEnd(AStart: QWord; const ASQL: string);
{ Relatorio por fase (instrucoes, ms de SQL, ms de parede) e as N mais lentas. }
procedure ProfileReport(AOut: TStrings; ATop: Integer = 15);
procedure ProfileReset;
{ Total de instrucoes e ms de SQL desde o ultimo ProfileReset. }
procedure ProfileTotals(out ACount, ASqlMs: Int64);

implementation

type
  TPhase = record
    Name: string;
    Count: Int64;
    SqlMs: Int64;
    StartTick: QWord;
    WallMs: Int64;
  end;

  TSlow = record
    Ms: Int64;
    SQL: string;
  end;

  TKind = record
    Name: string;
    Count: Int64;
    SqlMs: Int64;
  end;

var
  GKinds: array of TKind;
  GEnabled: Boolean = False;
  GPhases: array of TPhase;
  GCur: Integer = -1;
  GSlow: array of TSlow;

procedure EnableProfile(AValue: Boolean);
begin
  GEnabled := AValue;
end;

function ProfileEnabled: Boolean;
begin
  Result := GEnabled;
end;

procedure CloseCurrent;
begin
  if GCur >= 0 then
    GPhases[GCur].WallMs := GPhases[GCur].WallMs + Int64(GetTickCount64 - GPhases[GCur].StartTick);
end;

procedure ProfilePhase(const AName: string);
var
  I: Integer;
begin
  if not GEnabled then
    Exit;
  CloseCurrent;
  GCur := -1;
  for I := 0 to High(GPhases) do
    if GPhases[I].Name = AName then
      GCur := I;
  if GCur < 0 then
  begin
    SetLength(GPhases, Length(GPhases) + 1);
    GCur := High(GPhases);
    GPhases[GCur].Name := AName;
    GPhases[GCur].Count := 0;
    GPhases[GCur].SqlMs := 0;
    GPhases[GCur].WallMs := 0;
  end;
  GPhases[GCur].StartTick := GetTickCount64;
end;

procedure ProfileBegin(out AStart: QWord);
begin
  if GEnabled then
    AStart := GetTickCount64
  else
    AStart := 0;
end;

function KindOf(const ASQL: string): string;
var
  U: string;
  P: Integer;
begin
  U := UpperCase(Trim(Copy(ASQL, 1, 400)));
  if (Pos('ALTER TABLE', U) = 1) and (Pos('FOREIGN KEY', U) > 0) then
    Exit('ALTER TABLE ADD FOREIGN KEY');
  if Pos('INFORMATION_SCHEMA', U) > 0 then
    Exit('SELECT information_schema');
  P := Pos(' ', U);
  if P > 0 then
  begin
    Result := Copy(U, 1, P - 1);
    U := Trim(Copy(U, P + 1, 100));
    P := Pos(' ', U);
    if P > 0 then
      Result := Result + ' ' + Copy(U, 1, P - 1)
    else
      Result := Result + ' ' + U;
  end
  else
    Result := U;
end;

procedure AddKind(const ASQL: string; Ms: Int64);
var
  I: Integer;
  K: string;
begin
  K := KindOf(ASQL);
  for I := 0 to High(GKinds) do
    if GKinds[I].Name = K then
    begin
      Inc(GKinds[I].Count);
      GKinds[I].SqlMs := GKinds[I].SqlMs + Ms;
      Exit;
    end;
  SetLength(GKinds, Length(GKinds) + 1);
  GKinds[High(GKinds)].Name := K;
  GKinds[High(GKinds)].Count := 1;
  GKinds[High(GKinds)].SqlMs := Ms;
end;

procedure ProfileEnd(AStart: QWord; const ASQL: string);
var
  Ms: Int64;
  I, Min: Integer;
begin
  if not GEnabled then
    Exit;
  Ms := Int64(GetTickCount64 - AStart);
  AddKind(ASQL, Ms);
  if GCur < 0 then
    ProfilePhase('(sem fase)');
  Inc(GPhases[GCur].Count);
  GPhases[GCur].SqlMs := GPhases[GCur].SqlMs + Ms;
  if Length(GSlow) < 40 then
  begin
    SetLength(GSlow, Length(GSlow) + 1);
    GSlow[High(GSlow)].Ms := Ms;
    GSlow[High(GSlow)].SQL := Copy(ASQL, 1, 160);
  end
  else
  begin
    Min := 0;
    for I := 1 to High(GSlow) do
      if GSlow[I].Ms < GSlow[Min].Ms then
        Min := I;
    if Ms > GSlow[Min].Ms then
    begin
      GSlow[Min].Ms := Ms;
      GSlow[Min].SQL := Copy(ASQL, 1, 160);
    end;
  end;
end;

procedure ProfileReport(AOut: TStrings; ATop: Integer);
var
  I, J, Best: Integer;
  TotC, TotS, TotW: Int64;
  Used: array of Boolean;
begin
  if not GEnabled then
    Exit;
  CloseCurrent;
  if GCur >= 0 then
    GPhases[GCur].StartTick := GetTickCount64;
  TotC := 0; TotS := 0; TotW := 0;
  AOut.Add('fase | instrucoes | ms_sql | ms_parede');
  for I := 0 to High(GPhases) do
  begin
    AOut.Add(Format('%s | %d | %d | %d', [GPhases[I].Name, GPhases[I].Count,
      GPhases[I].SqlMs, GPhases[I].WallMs]));
    Inc(TotC, GPhases[I].Count);
    Inc(TotS, GPhases[I].SqlMs);
    Inc(TotW, GPhases[I].WallMs);
  end;
  AOut.Add(Format('TOTAL | %d | %d | %d', [TotC, TotS, TotW]));
  AOut.Add('tipo de instrucao | quantidade | ms_sql');
  for I := 0 to High(GKinds) do
    if GKinds[I].SqlMs >= 20 then
      AOut.Add(Format('%s | %d | %d', [GKinds[I].Name, GKinds[I].Count, GKinds[I].SqlMs]));
  AOut.Add('mais lentas:');
  SetLength(Used, Length(GSlow));
  for J := 1 to ATop do
  begin
    Best := -1;
    for I := 0 to High(GSlow) do
      if (not Used[I]) and ((Best < 0) or (GSlow[I].Ms > GSlow[Best].Ms)) then
        Best := I;
    if Best < 0 then
      Break;
    Used[Best] := True;
    AOut.Add(Format('  %d ms | %s', [GSlow[Best].Ms,
      StringReplace(GSlow[Best].SQL, LineEnding, ' ', [rfReplaceAll])]));
  end;
end;

procedure ProfileReset;
begin
  SetLength(GPhases, 0);
  SetLength(GSlow, 0);
  SetLength(GKinds, 0);
  GCur := -1;
end;

procedure ProfileTotals(out ACount, ASqlMs: Int64);
var
  I: Integer;
begin
  ACount := 0;
  ASqlMs := 0;
  for I := 0 to High(GKinds) do
  begin
    Inc(ACount, GKinds[I].Count);
    Inc(ASqlMs, GKinds[I].SqlMs);
  end;
end;

initialization
  GEnabled := GetEnvironmentVariable('DELTAMODEL_PROFILE') = '1';

end.
