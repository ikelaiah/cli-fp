unit CLI.Internal.Text;

{$mode objfpc}{$H+}{$J-}

interface

{ Removes NUL and ESC so caller text cannot inject terminal sequences. }
function SanitizeTerminalText(const Text: string): string;

{ Writes text that may contain Unicode. A Windows console receives it as UTF-16,
  because Write would convert it through code pages that lack most symbols.
  Redirected streams and other systems use Write. }
procedure WriteTerminalText(var Stream: System.Text; const Value: string);

{ Returns the candidate most similar to Text, or an empty string when none is
  close enough to be a likely typo. Comparison is case-insensitive. }
function ClosestMatch(const Text: string;
  const Candidates: array of string): string;

{ The executable's name as people type it; Windows drops the ".exe". }
function ProgramName: string;

implementation

uses
  {$IFDEF WINDOWS}Windows, {$ENDIF}SysUtils, Math;

function SanitizeTerminalText(const Text: string): string;
var
  i: Integer;
begin
  Result := Text;
  for i := Length(Result) downto 1 do
    if (Result[i] = #0) or (Result[i] = #27) then
      Delete(Result, i, 1);
end;

{$IFDEF WINDOWS}
function IsAscii(const Value: string): Boolean;
var
  Letter: Char;
begin
  for Letter in Value do
    if Ord(Letter) > 127 then
      Exit(False);
  Result := True;
end;

{ Source literals are UTF-8 even when their string is tagged with the system
  code page, so valid UTF-8 wins over the tag. }
function DecodeText(const Value: string): UnicodeString;
const
  RejectInvalid = $0008;  // MB_ERR_INVALID_CHARS
begin
  if MultiByteToWideChar(CP_UTF8, RejectInvalid, PChar(Value), Length(Value),
    nil, 0) > 0 then
    Result := UTF8Decode(Value)
  else
    Result := UnicodeString(Value);
end;

procedure WriteConsoleText(const Console: THandle; const Value: UnicodeString);
const
  MaxUnits = 8000;  // Older consoles reject writes of 64 KB or more
var
  Start, Count: Integer;
  Written: DWORD;
begin
  Start := 1;
  while Start <= Length(Value) do
  begin
    Count := Min(MaxUnits, Length(Value) - Start + 1);
    // Keep a surrogate pair in one write
    if (Start + Count <= Length(Value)) and
      (Value[Start + Count] >= #$DC00) and (Value[Start + Count] <= #$DFFF) then
      Dec(Count);
    Written := 0;
    if not WriteConsoleW(Console, @Value[Start], Count, Written, nil) then
      RaiseLastOSError;
    Inc(Start, Count);
  end;
end;
{$ENDIF}

procedure WriteTerminalText(var Stream: System.Text; const Value: string);
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Mode: DWORD;
begin
  Handle := TTextRec(Stream).Handle;
  Mode := 0;
  if not IsAscii(Value) and GetConsoleMode(Handle, Mode) then
  begin
    Flush(Stream);  // Keep earlier text first
    WriteConsoleText(Handle, DecodeText(Value));
    Exit;
  end;
{$ELSE}
begin
{$ENDIF}
  Write(Stream, Value);
end;

{ Counts the typos between A and B: a wrong, missing, extra, or swapped letter
  each count as one (optimal string alignment distance). }
function EditDistance(const A, B: string): Integer;
var
  Cost: array[0..2] of array of Integer;
  i, j, Current, Previous, Older: Integer;
begin
  // Keep the shorter string across the columns. A swap needs two rows back.
  if Length(A) < Length(B) then
    Exit(EditDistance(B, A));
  for i := 0 to 2 do
    SetLength(Cost[i], Length(B) + 1);
  for j := 0 to Length(B) do
    Cost[0][j] := j;

  for i := 1 to Length(A) do
  begin
    Current := i mod 3;
    Previous := (i - 1) mod 3;
    Older := (i + 1) mod 3;
    Cost[Current][0] := i;
    for j := 1 to Length(B) do
    begin
      Cost[Current][j] := Min(
        Min(Cost[Previous][j] + 1, Cost[Current][j - 1] + 1),
        Cost[Previous][j - 1] + Ord(A[i] <> B[j]));
      if (i > 1) and (j > 1) and (A[i] = B[j - 1]) and (A[i - 1] = B[j]) then
        Cost[Current][j] := Min(Cost[Current][j], Cost[Older][j - 2] + 1);
    end;
  end;
  Result := Cost[Length(A) mod 3][Length(B)];
end;

function ClosestMatch(const Text: string;
  const Candidates: array of string): string;
const
  MaxTypos = 2;
var
  Candidate, Query, Name: string;
  Distance, BestDistance: Integer;
begin
  Result := '';
  // Short words get a tighter limit, or every short name would look similar.
  BestDistance := Min(MaxTypos, Length(Text) div 3) + 1;
  Query := LowerCase(Text);
  for Candidate in Candidates do
  begin
    Name := LowerCase(Candidate);
    // Every extra byte costs an edit. A tie keeps the earlier candidate.
    if Abs(Length(Query) - Length(Name)) >= BestDistance then
      Continue;
    if Query = Name then
      Exit(Candidate);
    Distance := EditDistance(Query, Name);
    if Distance < BestDistance then
    begin
      BestDistance := Distance;
      Result := Candidate;
    end;
  end;
end;

function ProgramName: string;
begin
  Result := ExtractFileName(ParamStr(0));
  {$IFDEF WINDOWS}
  if SameText(ExtractFileExt(Result), '.exe') then
    Result := ChangeFileExt(Result, '');
  {$ENDIF}
end;

end.
