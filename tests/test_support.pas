unit Test_Support;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Application, CLI.Command;

type
  { Test command class }
  TTestCommand = class(TBaseCommand)
  public
    function Execute: Integer; override;
    function TestGetParameterValue(const Flag: string; out Value: string): Boolean;
  end;

  TRecordingCommand = class(TBaseCommand)
  private
    FExecuteCount: Integer;
    FLastName: string;
  public
    function Execute: Integer; override;
    property ExecuteCount: Integer read FExecuteCount;
    property LastName: string read FLastName;
  end;

function MakeArgs(const Values: array of string): TStringArray;

implementation

function TTestCommand.Execute: Integer;
begin
  Result := 0;
end;

function TTestCommand.TestGetParameterValue(const Flag: string; out Value: string): Boolean;
begin
  Result := GetParameterValue(Flag, Value);
end;

function TRecordingCommand.Execute: Integer;
begin
  Inc(FExecuteCount);
  if not GetParameterValue('--name', FLastName) then
    FLastName := '';
  Result := 0;
end;

function MakeArgs(const Values: array of string): TStringArray;
var
  i: Integer;
begin
  Result := nil;
  SetLength(Result, Length(Values));
  for i := 0 to Length(Values) - 1 do
    Result[i] := Values[i];
end;

end.
