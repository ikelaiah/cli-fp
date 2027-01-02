program TestRunner;

{$mode objfpc}{$H+}{$J-}

uses
  Classes, consoletestrunner, Test_Application, Test_Commands, Test_Parameters,
  Test_Parsing, Test_Internal_Parser, Test_Help, Test_Terminal,
  Test_Completion_Scripts, Test_Release_161, Test_Output, Test_Execution,
  Test_Suggestions, Test_Arguments;

type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'FPCUnit Console test runner';
  Application.Run;
  Application.Free;
end.
