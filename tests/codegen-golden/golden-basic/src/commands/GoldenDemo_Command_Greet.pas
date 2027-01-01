unit GoldenDemo_Command_Greet;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Interfaces, CLI.Command;

{ User-owned stub created by cli-fp-gen. Safe to edit. }
type
  TGreetCommand = class(TBaseCommand)
  public
    constructor Create; reintroduce;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

implementation

constructor TGreetCommand.Create;
begin
  inherited Create('greet', 'Say hello');
end;

function TGreetCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('TODO: Implement command "greet"');
  Result := 0;
end;

end.
