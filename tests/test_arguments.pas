unit Test_Arguments;

{$mode objfpc}{$H+}{$J-}

interface

uses
  Classes, SysUtils, fpcunit, CLI.Interfaces, Test_Support;

type
  TArgumentTests = class(TTestCase)
  private
    App: TTestApplication;
    Root, CopyCmd: TRecordingCommand;
    Lines, Errors: TStringList;
    function Invoke(const Args: array of string): Integer;
    procedure CheckCopy(const Args: array of string; const Source, Target, Quiet: string);
    procedure CheckCompletion(const Args: array of string; const Expected: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure InterleavedOptionsAndBooleans;
    procedure TerminatorAndBuiltIns;
    procedure RootSelectionAndNestedLeaves;
    procedure InvalidInputsDoNotDispatchOrLeak;
    procedure OptionalAndVariadicSlots;
    procedure RetainedArgumentsAreIndependent;
    procedure InvalidDefinitions;
    procedure HelpUsesDefinitions;
    procedure CompletionUsesTokenBoundaries;
  end;

implementation

uses
  testregistry, CLI.Command;

procedure TArgumentTests.SetUp;
begin
  Lines := TStringList.Create;
  Errors := TStringList.Create;
  Root := TRecordingCommand.Create('', 'Default');
  Root.AddArgument('file', 'Input path', ptPath);
  App := TTestApplication.Create('tool', '3', Root);
  CopyCmd := TRecordingCommand.Create('copy', 'Copy files');
  CopyCmd.AddArgument('source', 'File to copy', ptPath);
  CopyCmd.AddArgument('target', 'Destination', ptPath);
  CopyCmd.AddFlag('-q', '--quiet', 'Quiet');
  CopyCmd.AddStringParameter('-n', '--name', 'Name');
  CopyCmd.AddIntegerParameter('-c', '--count', 'Count');
  App.RegisterCommand(CopyCmd);
end;

procedure TArgumentTests.TearDown;
begin
  App.Free;
  Lines.Free;
  Errors.Free;
end;

function TArgumentTests.Invoke(const Args: array of string): Integer;
begin
  Lines.Clear;
  Errors.Clear;
  Result := App.RunCaptured(Args, Lines, Errors);
end;

procedure TArgumentTests.CheckCopy(const Args: array of string;
  const Source, Target, Quiet: string);
var
  Value: string;
begin
  AssertEquals(0, Invoke(Args));
  AssertEquals(2, CopyCmd.LastContext.ArgumentCount);
  AssertEquals(Source, CopyCmd.LastContext.ArgumentAt(0));
  AssertEquals(Target, CopyCmd.LastContext.ArgumentAt(1));
  AssertTrue(CopyCmd.LastContext.TryGetOption('-q', Value));
  AssertEquals(Quiet, Value);
end;

procedure TArgumentTests.InterleavedOptionsAndBooleans;
begin
  CheckCopy(['copy', 'a', '-q', 'b'], 'a', 'b', 'true');
  CheckCopy(['copy', '--quiet', 'false', 'b'], 'false', 'b', 'true');
  CheckCopy(['copy', '--quiet=false', 'a', 'b'], 'a', 'b', 'false');
  CheckCopy(['copy', 'a', '-c', '-3', 'b', '-n', 'x', '--name=--'], 'a', 'b', 'false');
  AssertEquals('--', CopyCmd.LastName);
  AssertEquals(1, Invoke(['copy', '-n', 'a', 'b']));
  AssertTrue(Pos('target', Errors.Text) > 0);
end;

procedure TArgumentTests.TerminatorAndBuiltIns;
begin
  AssertEquals(0, Invoke(['copy', 'a', '--help', '--version']));
  AssertTrue(Pos('tool version 3', Lines.Text) > 0);
  AssertEquals(0, Invoke(['copy', 'a', '-h']));
  AssertEquals(0, CopyCmd.ExecuteCount);
  CheckCopy(['copy', '--', '--help', '--'], '--help', '--', 'false');
  CheckCopy(['copy', 'a', '--', '--version'], 'a', '--version', 'false');
  CheckCopy(['copy', '-n', '--', '-2', '-q'], '-2', '-q', 'false');
  AssertEquals('', CopyCmd.LastName);
end;

procedure TArgumentTests.RootSelectionAndNestedLeaves;
var
  Group: TGroupCommand;
  Leaf: TRecordingCommand;
begin
  AssertEquals(1, Invoke(['other']));
  AssertTrue(Pos('Unknown command', Errors.Text) > 0);
  AssertEquals(0, Invoke(['--', 'copy']));
  AssertEquals('copy', Root.LastContext.ArgumentAt(0));
  App.Free;
  Root := TRecordingCommand.Create('', 'Default');
  Root.AddArgument('file', 'Path');
  App := TTestApplication.Create('tool', '3', Root);
  AssertEquals(0, Invoke(['plain']));
  AssertEquals('plain', Root.LastContext.ArgumentAt(0));
  AssertEquals(1, Invoke([]));
  Group := TGroupCommand.Create('repo', 'Repositories');
  Leaf := TRecordingCommand.Create('show', 'Show');
  Leaf.AddArgument('ref', 'Reference');
  Group.AddSubCommand(Leaf);
  App.RegisterCommand(Group);
  AssertEquals(0, Invoke(['repo', 'show', 'main']));
  AssertEquals('main', Leaf.LastContext.ArgumentAt(0));
  AssertEquals(1, Invoke(['repo', 'show']));
  AssertTrue(Pos('repo show --help', Errors.Text) > 0);
  AssertEquals(1, Invoke(['repo', '--', 'show']));
end;

procedure TArgumentTests.InvalidInputsDoNotDispatchOrLeak;
begin
  App.DebugMode := True;
  AssertEquals(1, Invoke(['copy', 'secret', '--count=invalid']));
  AssertTrue(Pos('integer', Errors.Text) > 0);
  AssertEquals(0, Pos('secret', Lines.Text + Errors.Text));
  AssertEquals(1, Invoke(['copy', 'a']));
  AssertTrue(Pos('target', Errors.Text) > 0);
  AssertEquals(1, Invoke(['copy', 'a', 'b', '--', 'secret']));
  AssertTrue(Pos('position 3', Errors.Text) > 0);
  AssertEquals(0, Pos('secret', Lines.Text + Errors.Text));
  AssertEquals(0, CopyCmd.ExecuteCount);
  CheckCopy(['copy', 'secret', 'b'], 'secret', 'b', 'false');
  AssertEquals(0, Pos('secret', Lines.Text + Errors.Text));
end;

procedure TArgumentTests.OptionalAndVariadicSlots;
var
  Cmd: TRecordingCommand;
begin
  Cmd := TRecordingCommand.Create('sum', 'Sum');
  Cmd.AddArgument('number', 'Numbers', ptInteger, True, True);
  App.RegisterCommand(Cmd);
  AssertEquals(1, Invoke(['sum']));
  AssertEquals(1, Invoke(['sum', '2', 'secret']));
  AssertTrue(Pos('number', Errors.Text) > 0);
  AssertEquals(0, Pos('secret', Errors.Text));
  AssertEquals(0, Invoke(['sum', '1', '--', '-2']));
  AssertEquals('-2', Cmd.LastContext.ArgumentAt(1));
  Cmd := TRecordingCommand.Create('list', 'List');
  Cmd.AddArgument('mode', 'Mode', ptEnum, False, False, 'all|new');
  Cmd.AddArgument('files', 'Files', ptPath, False, True);
  App.RegisterCommand(Cmd);
  AssertEquals(0, Invoke(['list']));
  AssertEquals(0, Cmd.LastContext.ArgumentCount);
  AssertEquals(1, Invoke(['list', 'bad']));
  AssertEquals(0, Invoke(['list', 'ALL', 'a', 'b']));
  AssertEquals(3, Cmd.LastContext.ArgumentCount);
end;

procedure TArgumentTests.RetainedArgumentsAreIndependent;
const
  InvalidIndices: array[0..1] of Integer = (-1, 2);
var
  Saved: IExecutionContext;
  Slots: specialize TArray<TArgumentSpec>;
  Index: Integer;
begin
  Slots := CopyCmd.Arguments;
  Slots[0].Name := 'changed';
  AssertEquals('source', CopyCmd.Arguments[0].Name);
  CheckCopy(['copy', '', 'first'], '', 'first', 'false');
  Saved := CopyCmd.LastContext;
  CheckCopy(['copy', 'a', 'second'], 'a', 'second', 'false');
  FreeAndNil(App);
  AssertEquals('first', Saved.ArgumentAt(1));
  for Index in InvalidIndices do
    try
      Saved.ArgumentAt(Index);
      Fail('Invalid index accepted');
    except
      on E: ERangeError do AssertTrue(E.Message <> '');
    end;
end;

procedure TArgumentTests.InvalidDefinitions;
var
  Cmd: TRecordingCommand;
  Child: ICommand;
  i: Integer;
begin
  for i := 1 to 8 do
  begin
    Cmd := TRecordingCommand.Create('cmd', 'Test');
    Child := TRecordingCommand.Create('child', 'Child');
    try
      case i of
        1: Cmd.AddArgument('file', 'File');
        2: Cmd.AddArgument('items', 'List', ptPath, True, True);
        3: Cmd.AddArgument('first', 'Optional', ptString, False);
        4: Cmd.AddSubCommand(Child);
        5: Cmd.AddArgument('file', 'File');
      end;
      try
        case i of
          1: Cmd.AddArgument('FILE', 'Duplicate');
          2, 3, 4: Cmd.AddArgument('next', 'Required');
          5: Cmd.AddSubCommand(Child);
          6: Cmd.AddArgument(' ', 'Empty');
          7: Cmd.AddArgument('mode', 'Mode', ptEnum);
          8: Cmd.AddArgument('text', 'Text', ptString, True, False, 'a|b');
        end;
        Fail('Invalid definition accepted: ' + IntToStr(i));
      except
        on E: EArgumentException do AssertTrue(E.Message <> '');
      end;
    finally
      Cmd.Free;
    end;
  end;
end;

procedure TArgumentTests.HelpUsesDefinitions;
var
  Cmd: TRecordingCommand;
begin
  Cmd := TRecordingCommand.Create('send', 'Send');
  Cmd.AddArgument('mode', 'Mode', ptEnum, False, False, 'fast|slow');
  Cmd.AddArgument('file', 'Inputs', ptPath, False, True);
  App.RegisterCommand(Cmd);
  AssertEquals(0, Invoke(['--help']));
  AssertTrue(Pos('[options] <file>', Lines.Text) > 0);
  AssertEquals(0, Invoke(['copy', '--help']));
  AssertTrue(Pos('copy [options] <source> <target>', Lines.Text) > 0);
  AssertTrue(Pos('Arguments:', Lines.Text) > 0);
  AssertEquals(0, Invoke(['send', '--help']));
  AssertTrue(Pos('[mode] [file]...', Lines.Text) > 0);
  AssertEquals(0, Invoke(['--help-complete']));
  AssertTrue(Pos('one of: fast, slow', Lines.Text) > 0);
end;

procedure TArgumentTests.CheckCompletion(const Args: array of string; const Expected: string);
var
  Candidates: TStringList;
begin
  Candidates := App.Complete(Args);
  try
    AssertEquals(Expected, Candidates.CommaText);
  finally
    Candidates.Free;
  end;
end;

procedure TArgumentTests.CompletionUsesTokenBoundaries;
var
  Cmd: TRecordingCommand;
begin
  Cmd := TRecordingCommand.Create('paint', 'Paint');
  Cmd.AddStringParameter('-n', '--name', 'Name');
  Cmd.AddFlag('-q', '--quiet', 'Quiet');
  Cmd.AddArgument('color', 'Color', ptEnum, True, True, 'red|green');
  App.RegisterCommand(Cmd);
  CheckCompletion(['paint', '-n', 'Ada', '-q', ''], 'red,green,:4');
  CheckCompletion(['paint', '--quiet=false', 'red', 'g'], 'green,:4');
  CheckCompletion(['paint', '--', ''], 'red,green,:4');
  CheckCompletion(['paint', '--', '--'], ':4');
  CheckCompletion(['copy', '--', '-'], ':0');
  CheckCompletion(['--', ''], ':0');
end;

initialization
  RegisterTest(TArgumentTests);
end.
