unit GoldenDemo_Command_Types;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Interfaces, CLI.Command;

{ User-owned stub created by cli-fp-gen. Safe to edit. }
type
  TTypesCommand = class(TBaseCommand)
  public
    constructor Create; reintroduce;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

implementation

constructor TTypesCommand.Create;
begin
  inherited Create('types', 'Parameter type showcase');
end;

function TTypesCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('TODO: Implement command "types"');
  Result := 0;
end;

end.
