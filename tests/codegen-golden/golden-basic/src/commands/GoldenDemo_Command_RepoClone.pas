unit GoldenDemo_Command_RepoClone;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Interfaces, CLI.Command;

{ User-owned stub created by cli-fp-gen. Safe to edit. }
type
  TRepoCloneCommand = class(TBaseCommand)
  public
    constructor Create; reintroduce;
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

implementation

constructor TRepoCloneCommand.Create;
begin
  inherited Create('clone', 'Clone repo');
end;

function TRepoCloneCommand.Execute(const Context: IExecutionContext): Integer;
begin
  WriteLn('TODO: Implement command "repo/clone"');
  Result := 0;
end;

end.
