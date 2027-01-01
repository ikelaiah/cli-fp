unit Test_Support;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, CLI.Interfaces, CLI.Application, CLI.Command;

type
  TTestApplication = class(TCLIApplication)
  public
    function RunCaptured(const Args: array of string; Output: TStrings;
      Errors: TStrings = nil): Integer;
    function Complete(const Tokens: array of string): TStringList;
  end;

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

implementation

uses
  SysUtils, CLI.Console, CLI.Internal.Text;

type
  TRecorder = class
    Output, Errors: TStrings;
    procedure WriteOutput(const Text: string; const Color: TConsoleColor;
      const UseColor: Boolean);
    procedure WriteError(const Text: string; const Color: TConsoleColor;
      const UseColor: Boolean);
  end;

procedure TRecorder.WriteOutput(const Text: string; const Color: TConsoleColor;
  const UseColor: Boolean);
begin
  Output.Add(SanitizeTerminalText(Text));
end;

procedure TRecorder.WriteError(const Text: string; const Color: TConsoleColor;
  const UseColor: Boolean);
begin
  if Errors = nil then
    raise Exception.Create('Unexpected stderr: ' + Text);
  Errors.Add(SanitizeTerminalText(Text));
end;

function TTestApplication.RunCaptured(const Args: array of string;
  Output, Errors: TStrings): Integer;
var
  Recorder: TRecorder;
begin
  Recorder := TRecorder.Create;
  try
    Recorder.Output := Output;
    Recorder.Errors := Errors;
    Result := RunWithWriters(Args, @Recorder.WriteOutput, @Recorder.WriteError);
  finally
    Recorder.Free;
  end;
end;

function TTestApplication.Complete(const Tokens: array of string): TStringList;
var
  Args: CLI.Application.TStringArray;
  i: Integer;
begin
  SetLength(Args, Length(Tokens) + 1);
  Args[0] := '__complete';
  for i := 0 to High(Tokens) do
    Args[i + 1] := Tokens[i];
  Result := TStringList.Create;
  try
    if RunCaptured(Args, Result) <> 0 then
      raise Exception.Create('Completion request failed');
  except
    Result.Free;
    raise;
  end;
end;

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

end.
