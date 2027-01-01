unit Test_Application;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit, CLI.Interfaces;

type
  TApplicationTests = class(TTestCase)
  private
    FApp: ICLIApplication;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure Test_1_1_CreateApplication;
    procedure Test_1_2_ApplicationVersion;
    procedure Test_1_3_RegisterCommand;
    procedure Test_1_4_DuplicateCommand;
    procedure Test_1_5_DebugMode;
    procedure Test_9_1_InvalidRegisteredCommand;
    procedure Test_9_2_NilRegisteredCommand;
  end;

implementation

uses
  Classes, SysUtils, testregistry, CLI.Application, CLI.Command,
  Test_Support;

procedure TApplicationTests.SetUp;
begin
  FApp := CreateCLIApplication('TestApp', '1.0.0');
end;

procedure TApplicationTests.TearDown;
begin
  FApp := nil;
  inherited;
end;

procedure TApplicationTests.Test_1_1_CreateApplication;
begin
  AssertNotNull('Application should be created', FApp);
end;

procedure TApplicationTests.Test_1_2_ApplicationVersion;
var
  App: TCLIApplication;
begin
  App := TCLIApplication.Create('TestApp', '2.0.0');
  try
    AssertEquals('Version should match', '2.0.0', App.Version);
  finally
    App.Free;
  end;
end;

procedure TApplicationTests.Test_1_3_RegisterCommand;
var
  Snapshot: specialize TArray<ICommand>;
begin
  FApp.RegisterCommand(TTestCommand.Create('test', 'Test command'));
  Snapshot := (FApp as TCLIApplication).Commands;
  AssertEquals(1, Length(Snapshot));
  Snapshot[0] := nil;
  AssertEquals('Editing a snapshot should leave the command registered', 0,
    FApp.Run(['test']));
end;

procedure TApplicationTests.Test_1_4_DuplicateCommand;
var
  Cmd1, Cmd2: ICommand;
begin
  Cmd1 := TTestCommand.Create('test', 'Test command 1');
  Cmd2 := TTestCommand.Create('test', 'Test command 2');

  FApp.RegisterCommand(Cmd1);
  Cmd1 := nil;

  try
    FApp.RegisterCommand(Cmd2);
    Fail('Should not allow duplicate command names');
  except
    on E: Exception do
      AssertTrue('Should raise exception for duplicate command', True);
  end;
end;

procedure TApplicationTests.Test_1_5_DebugMode;
begin
  (FApp as TCLIApplication).DebugMode := True;
  AssertTrue('Debug mode should be enabled', (FApp as TCLIApplication).DebugMode);
end;

procedure TApplicationTests.Test_9_1_InvalidRegisteredCommand;
var
  Cmd: TTestCommand;
  Raised: Boolean;
begin
  Cmd := TTestCommand.Create('bad command', 'Invalid command');
  Raised := False;
  try
    try
      FApp.RegisterCommand(Cmd);
    except
      on E: Exception do
        Raised := Pos('invalid command-name', LowerCase(E.Message)) > 0;
    end;
  finally
    Cmd.Free;
  end;
  AssertTrue('Invalid registered command names should fail clearly', Raised);
end;

procedure TApplicationTests.Test_9_2_NilRegisteredCommand;
var
  Cmd: ICommand;
  Raised: Boolean;
begin
  Cmd := nil;
  Raised := False;
  try
    FApp.RegisterCommand(Cmd);
  except
    on E: Exception do
      Raised := Pos('cannot be nil', LowerCase(E.Message)) > 0;
  end;
  AssertTrue('Nil registered commands should be rejected', Raised);
end;

initialization
  RegisterTest(TApplicationTests);

end.
