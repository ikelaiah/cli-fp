unit Test_Support;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Interfaces, CLI.Application, CLI.Command;

type
  { Test command class }
  TTestCommand = class(TBaseCommand)
  public
    LastContext: IExecutionContext;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

  TRecordingCommand = class(TBaseCommand)
  private
    FExecuteCount: Integer;
    FLastName: string;
  public
    LastContext: IExecutionContext;
    function Execute(const Context: IExecutionContext): Integer; override;
    property ExecuteCount: Integer read FExecuteCount;
    property LastName: string read FLastName;
  end;

function MakeArgs(const Values: array of string): TStringArray;

implementation

function TTestCommand.Execute(const Context: IExecutionContext): Integer;
begin
  LastContext := Context;
  Result := 0;
end;

function TRecordingCommand.Execute(const Context: IExecutionContext): Integer;
begin
  LastContext := Context;
  Inc(FExecuteCount);
  if not Context.TryGetOption('--name', FLastName) then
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
