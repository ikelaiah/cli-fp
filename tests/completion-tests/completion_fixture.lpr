program CompletionFixture;

{$mode objfpc}{$H+}{$J-}

{ Small executable used by the shell-specific completion CI contracts. }

uses
  CLI.Interfaces, CLI.Application, CLI.Command;

type
  TCompletionFixtureCommand = class(TBaseCommand)
  public
    function Execute(const Context: IExecutionContext): Integer; override;
  end;

function TCompletionFixtureCommand.Execute(const Context: IExecutionContext): Integer;
begin
  Result := 0;
end;

var
  App: TCLIApplication;
  Deploy, Target: TCompletionFixtureCommand;
  ExitCode: Integer;
begin
  App := TCLIApplication.Create('completion-fixture', '1.6.0');
  try
    Deploy := TCompletionFixtureCommand.Create('deploy', 'Deploy an application');
    Deploy.AddFlag('-d', '--verbose', 'Verbose output');
    Deploy.AddStringParameter('-o', '--output', 'Output file');
    Target := TCompletionFixtureCommand.Create('target', 'Manage targets');
    Target.AddFlag('-f', '--force', 'Force the operation');
    Target.AddArgument('region', 'Region', ptEnum, False, False, 'north|south|west coast|:4');
    Deploy.AddSubCommand(Target);
    App.RegisterCommand(Deploy);
    ExitCode := App.Execute;
  finally
    App.Free;
  end;
  Halt(ExitCode);
end.
