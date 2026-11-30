unit CLI.Internal.Text;

{$mode objfpc}{$H+}{$J-}

interface

{ Removes NUL and ESC so caller text cannot inject terminal sequences. }
function SanitizeTerminalText(const Text: string): string;

{ Returns the candidate most similar to Text, or an empty string when none is
  close enough to be a likely typo. Comparison is case-insensitive. }
function ClosestMatch(const Text: string;
  const Candidates: array of string): string;

implementation

uses
  SysUtils, Math;

function SanitizeTerminalText(const Text: string): string;
var
  i: Integer;
begin
  Result := Text;
  for i := Length(Result) downto 1 do
    if (Result[i] = #0) or (Result[i] = #27) then
      Delete(Result, i, 1);
end;

{ Counts the typos between A and B: a wrong, missing, extra, or swapped letter
  each count as one (optimal string alignment distance). }
function EditDistance(const A, B: string): Integer;
var
  Cost: array of array of Integer;
  i, j: Integer;
begin
  Cost := nil;
  SetLength(Cost, Length(A) + 1, Length(B) + 1);
  for i := 0 to Length(A) do
    Cost[i][0] := i;
  for j := 0 to Length(B) do
    Cost[0][j] := j;

  for i := 1 to Length(A) do
    for j := 1 to Length(B) do
    begin
      Cost[i][j] := Min(
        Min(Cost[i - 1][j] + 1, Cost[i][j - 1] + 1),
        Cost[i - 1][j - 1] + Ord(A[i] <> B[j]));
      if (i > 1) and (j > 1) and (A[i] = B[j - 1]) and (A[i - 1] = B[j]) then
        Cost[i][j] := Min(Cost[i][j], Cost[i - 2][j - 2] + 1);
    end;
  Result := Cost[Length(A)][Length(B)];
end;

function ClosestMatch(const Text: string;
  const Candidates: array of string): string;
const
  MaxTypos = 2;
var
  Candidate: string;
  Distance, BestDistance: Integer;
begin
  Result := '';
  // Short words get a tighter limit, or every short name would look similar.
  BestDistance := Min(MaxTypos, Length(Text) div 3) + 1;
  for Candidate in Candidates do
  begin
    Distance := EditDistance(LowerCase(Text), LowerCase(Candidate));
    if Distance < BestDistance then
    begin
      BestDistance := Distance;
      Result := Candidate;
    end;
  end;
end;

end.
