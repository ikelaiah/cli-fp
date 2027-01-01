unit Test_Terminal;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit;

type
  TTerminalTests = class(TTestCase)
  published
    procedure Test_6_1_BasicColors;
    procedure Test_6_2_BrightColors;
    procedure Test_6_3_BackgroundColors;
    procedure Test_6_4_ColorReset;
    procedure Test_6_5_WriteWithColors;
    procedure Test_8_1_ProgressBarBounds;
    procedure Test_9_9_TerminalTextSanitization;
    procedure Test_11_1_ProgressCaptionTerminalSanitization;
  end;

implementation

uses
  Classes, SysUtils, testregistry, CLI.Interfaces, CLI.Application, CLI.Command,
  Test_Support, CLI.Progress, CLI.Console, CLI.Internal.Text;

type
  TRecordingProgressBar = class(TProgressBar)
  private
    FLastText: string;
  protected
    procedure RenderText(const Text: string); override;
  public
    property LastText: string read FLastText;
  end;

procedure TRecordingProgressBar.RenderText(const Text: string);
begin
  FLastText := Text;
end;

procedure TTerminalTests.Test_6_1_BasicColors;
begin
  try
    // Test basic colors
    TConsole.WriteLn('Testing basic colors:', ccWhite);
    TConsole.WriteLn('Black text', ccBlack);
    TConsole.WriteLn('Blue text', ccBlue);
    TConsole.WriteLn('Green text', ccGreen);
    TConsole.WriteLn('Cyan text', ccCyan);
    TConsole.WriteLn('Red text', ccRed);
    TConsole.WriteLn('Magenta text', ccMagenta);
    TConsole.WriteLn('Yellow text', ccYellow);
    TConsole.WriteLn('White text', ccWhite);
    AssertTrue('Basic colors should not raise exceptions', True);
  finally
    TConsole.ResetColors;
  end;
end;

procedure TTerminalTests.Test_6_2_BrightColors;
begin
  try
    // Test bright colors
    TConsole.WriteLn('Testing bright colors:', ccWhite);
    TConsole.WriteLn('Bright Black text', ccBrightBlack);
    TConsole.WriteLn('Bright Blue text', ccBrightBlue);
    TConsole.WriteLn('Bright Green text', ccBrightGreen);
    TConsole.WriteLn('Bright Cyan text', ccBrightCyan);
    TConsole.WriteLn('Bright Red text', ccBrightRed);
    TConsole.WriteLn('Bright Magenta text', ccBrightMagenta);
    TConsole.WriteLn('Bright Yellow text', ccBrightYellow);
    TConsole.WriteLn('Bright White text', ccBrightWhite);
    AssertTrue('Bright colors should not raise exceptions', True);
  finally
    TConsole.ResetColors;
  end;
end;

procedure TTerminalTests.Test_6_3_BackgroundColors;
begin
  try
    // Test background colors
    TConsole.WriteLn('Testing background colors:', ccWhite);
    TConsole.SetBackgroundColor(ccBlue);
    TConsole.WriteLn('Text with blue background', ccWhite);
    TConsole.SetBackgroundColor(ccGreen);
    TConsole.WriteLn('Text with green background', ccBlack);
    AssertTrue('Background colors should not raise exceptions', True);
  finally
    TConsole.ResetColors;
  end;
end;

procedure TTerminalTests.Test_6_4_ColorReset;
begin
  try
    // Test color reset functionality
    TConsole.WriteLn('Testing color reset:', ccWhite);
    TConsole.SetForegroundColor(ccRed);
    TConsole.SetBackgroundColor(ccYellow);
    TConsole.Write('Colored text');
    TConsole.ResetColors;
    TConsole.WriteLn(' - should be back to default colors');
    AssertTrue('Color reset should not raise exceptions', True);
  finally
    TConsole.ResetColors; // Make absolutely sure colors are reset
  end;
end;

procedure TTerminalTests.Test_6_5_WriteWithColors;
begin
  try
    // Test Write and WriteLn with colors
    TConsole.WriteLn('Testing Write/WriteLn with colors:', ccWhite);
    TConsole.Write('This is ', ccWhite);
    TConsole.Write('multi', ccRed);
    TConsole.Write('-', ccWhite);
    TConsole.Write('colored', ccBlue);
    TConsole.WriteLn(' text', ccGreen);
    AssertTrue('Write with colors should not raise exceptions', True);
  finally
    TConsole.ResetColors;
  end;
end;

procedure TTerminalTests.Test_8_1_ProgressBarBounds;
var
  Progress: TRecordingProgressBar;
begin
  Progress := TRecordingProgressBar.Create(0, 10);
  try
    Progress.Start;
    Progress.Update(0);
    AssertEquals('A zero total should render an empty progress bar',
      '[          ]   0%', Progress.LastText);
    Progress.Stop;
  finally
    Progress.Free;
  end;

  Progress := TRecordingProgressBar.Create(10, 10);
  try
    Progress.Start;
    Progress.Update(0);
    AssertEquals('Zero progress should render an empty progress bar',
      '[          ]   0%', Progress.LastText);
    Progress.Update(5);
    AssertEquals('Partial progress should render a partial progress bar',
      '[=====     ]  50%', Progress.LastText);
    Progress.Update(10);
    AssertEquals('Complete progress should fill the configured width',
      '[==========] 100%', Progress.LastText);
    Progress.Update(15);
    AssertEquals('Progress beyond total should remain visually clamped',
      '[==========] 100%', Progress.LastText);
    Progress.Stop;
  finally
    Progress.Free;
  end;

  Progress := TRecordingProgressBar.Create(1, MaxProgressBarWidth + 1000);
  try
    Progress.Start;
    Progress.Update(1);
    AssertTrue('Pathological progress widths should be capped',
      Length(Progress.LastText) <= MaxProgressBarWidth + 10);
    Progress.Stop;
  finally
    Progress.Free;
  end;
end;

procedure TTerminalTests.Test_9_9_TerminalTextSanitization;
var
  App: TCLIApplication;
  Cmd: TTestCommand;
  Output: TStringList;
begin
  AssertEquals('Terminal sanitization should remove ESC and NUL while preserving text',
    'Safe[31m' + #13#10 + '✓',
    SanitizeTerminalText('Safe' + #27 + '[31m' + #0 + #13#10 + '✓'));

  App := TCLIApplication.Create('TestApp', '1.5.0');
  Cmd := TTestCommand.Create('safe', 'Description' + #27 + '[31m' + #0);
  Output := TStringList.Create;
  try
    App.RegisterCommand(Cmd);
    AssertEquals('Help should remain available for sanitized descriptions', 0,
      App.TestExecuteAndCapture(MakeArgs(['--help']), Output));
    AssertTrue('Help should preserve printable description text',
      Pos('Description[31m', Output.Text) > 0);
    AssertEquals('Captured help should contain no ESC characters', 0,
      Pos(#27, Output.Text));
    AssertEquals('Captured help should contain no NUL characters', 0,
      Pos(#0, Output.Text));
  finally
    Output.Free;
    App.Free;
  end;
end;

procedure TTerminalTests.Test_11_1_ProgressCaptionTerminalSanitization;
var
  Progress: TProgressBar;
  SavedOutput: Text;
  OutputFileName: string;
  Stream: TFileStream;
  Captured: string;
begin
  OutputFileName := GetTempFileName(GetTempDir, 'cli-fp-progress-');
  SavedOutput := Output;
  AssignFile(Output, OutputFileName);
  Rewrite(Output);
  try
    Progress := TProgressBar.Create(1, 1);
    try
      Progress.Start;
      Progress.Update(1, 'caption' + #27 + '[31m' + #0);
      Progress.Stop;
    finally
      Progress.Free;
    end;
  finally
    Close(Output);
    Output := SavedOutput;
  end;

  try
    Stream := TFileStream.Create(OutputFileName, fmOpenRead or fmShareDenyWrite);
    try
      SetLength(Captured, Stream.Size);
      if Stream.Size > 0 then
        Stream.ReadBuffer(Captured[1], Stream.Size);
    finally
      Stream.Free;
    end;

    AssertEquals('Progress rendering must retain its redraw carriage return',
      #13, Captured[1]);
    AssertTrue('Progress captions must not emit ESC', Pos(#27, Captured) = 0);
    AssertTrue('Progress captions must not emit NUL', Pos(#0, Captured) = 0);
    AssertTrue('Progress captions should retain safe text',
      Pos('caption[31m', Captured) > 0);
  finally
    DeleteFile(OutputFileName);
  end;
end;

initialization
  RegisterTest(TTerminalTests);

end.
