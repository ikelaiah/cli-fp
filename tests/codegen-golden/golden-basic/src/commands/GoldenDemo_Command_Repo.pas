unit GoldenDemo_Command_Repo;

{$mode objfpc}{$H+}{$J-}

interface

uses
  CLI.Interfaces, CLI.Command;

{ User-owned stub created by cli-fp-gen. Safe to edit. }
type
  TRepoCommand = class(TGroupCommand)
  public
    constructor Create; reintroduce;
  end;

implementation

constructor TRepoCommand.Create;
begin
  inherited Create('repo', 'Repository tools');
end;

end.
