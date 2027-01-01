unit CLI.Console;

{$mode objfpc}{$H+}{$J-}

{ This unit provides console output functionality with color support.
  It handles both Windows and ANSI terminal color codes, cursor movement,
  and text formatting. The unit automatically detects the platform and
  uses appropriate methods for console manipulation. }

interface

type
  { Console colors enumeration
    Supports both standard and bright colors
    Note: Not all terminals support bright colors }
  TConsoleColor = (
    ccBlack, ccBlue, ccGreen, ccCyan, 
    ccRed, ccMagenta, ccYellow, ccWhite,
    ccBrightBlack, ccBrightBlue, ccBrightGreen, ccBrightCyan,
    ccBrightRed, ccBrightMagenta, ccBrightYellow, ccBrightWhite
  );

  { A line destination borrowed by a single invocation. }
  TCLIWriter = procedure(const Text: string; const Color: TConsoleColor = ccWhite;
    const UseColor: Boolean = False) of object;

  { TConsole - Static class for console operations
    Provides:
    - Color text output
    - Cursor movement
    - Line clearing
    - Position saving/restoring }
  TConsole = class
  private
    class var FDefaultAttr: Word;  // Stores initial console attributes
{$IFDEF WINDOWS}
    class var FOriginalMode: LongWord;  // Console mode to restore on exit
    class var FModeChanged: Boolean;    // True when we enabled ANSI support
    class var FAnsiSupported: Boolean;  // True when the console accepts ANSI
{$ENDIF}
    
    { Initializes console settings
      Called automatically in initialization section
      Platform-specific: Stores initial attributes on Windows }
    class procedure InitConsole;
    class function ColorsEnabled: Boolean;
    class function ErrorColorsEnabled: Boolean;

    { True when the terminal understands ANSI cursor sequences }
    class function AnsiEnabled: Boolean;
{$IFDEF WINDOWS}
    class procedure RestoreConsole;
{$ENDIF}
  public
    { Sets text foreground color
      @param Color The color to set for subsequent text output }
    class procedure SetForegroundColor(const Color: TConsoleColor);
    
    { Sets text background color
      @param Color The color to set for text background }
    class procedure SetBackgroundColor(const Color: TConsoleColor);
    
    { Resets colors to console defaults
      Note: Uses stored default attributes on Windows }
    class procedure ResetColors;
    
    { Clears the current line
      Note: Moves cursor to start of line }
    class procedure ClearLine;
    
    { Moves cursor up specified number of lines
      @param Lines Number of lines to move up (default 1) }
    class procedure MoveCursorUp(const Lines: Integer = 1);
    
    { Moves cursor down specified number of lines
      @param Lines Number of lines to move down (default 1) }
    class procedure MoveCursorDown(const Lines: Integer = 1);
    
    { Moves cursor left specified number of columns
      @param Columns Number of columns to move left (default 1) }
    class procedure MoveCursorLeft(const Columns: Integer = 1);
    
    { Moves cursor right specified number of columns
      @param Columns Number of columns to move right (default 1) }
    class procedure MoveCursorRight(const Columns: Integer = 1);
    
    { Saves current cursor position
      Note: Can be restored with RestoreCursorPosition }
    class procedure SaveCursorPosition;
    
    { Restores previously saved cursor position
      Note: Must be preceded by SaveCursorPosition }
    class procedure RestoreCursorPosition;
    
    { Writes text without line ending
      @param Text The text to write }
    class procedure Write(const Text: string); overload;
    
    { Writes colored text without line ending
      @param Text The text to write
      @param FgColor The color to use for the text }
    class procedure Write(const Text: string; const FgColor: TConsoleColor); overload;
    
    { Writes text with line ending
      @param Text The text to write }
    class procedure WriteLn(const Text: string); overload;
    
    { Writes colored text with line ending
      @param Text The text to write
      @param FgColor The color to use for the text }
    class procedure WriteLn(const Text: string; const FgColor: TConsoleColor); overload;

    { Writes a line to stderr, so redirected output stays free of messages
      @param Text The text to write }
    class procedure WriteErrorLn(const Text: string); overload;

    { Writes a colored line to stderr
      @param Text The text to write
      @param FgColor The color to use for the text }
    class procedure WriteErrorLn(const Text: string; const FgColor: TConsoleColor); overload;
  end;

implementation

uses
  SysUtils, {$IFDEF WINDOWS}Windows{$ELSE}termio{$ENDIF}, CLI.Internal.Text;

{$IFDEF WINDOWS}
const
  EnableVirtualTerminalProcessing = $0004;
{$ELSE}
const
  AnsiForegroundBase = 30;
  AnsiBackgroundBase = 40;

{ Returns the ANSI sequence for Color. TConsoleColor follows the Windows order,
  in which red and blue are swapped compared with ANSI. }
function AnsiColor(const Color: TConsoleColor; const Base: Integer): string;
const
  AnsiOrder: array[0..7] of Integer = (0, 4, 2, 6, 1, 5, 3, 7);
  BrightOffset = 60;
var
  Code: Integer;
begin
  Code := Base + AnsiOrder[Ord(Color) mod 8];
  if Color >= ccBrightBlack then
    Code := Code + BrightOffset;
  Result := #27'[' + IntToStr(Code) + 'm';
end;
{$ENDIF}

{ True when output to Stream may be colored: it is a terminal, and the user has
  not set NO_COLOR. }
function StreamSupportsColor(
  const Stream: {$IFDEF WINDOWS}DWORD{$ELSE}LongInt{$ENDIF}): Boolean;
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Mode: DWORD;
{$ENDIF}
begin
  if SysUtils.GetEnvironmentVariable('NO_COLOR') <> '' then
    Exit(False);
{$IFDEF WINDOWS}
  Mode := 0;
  Handle := GetStdHandle(Stream);
  Result := (Handle <> INVALID_HANDLE_VALUE) and GetConsoleMode(Handle, Mode);
{$ELSE}
  Result := isatty(Stream) = 1;
{$ENDIF}
end;

{ InitConsole: Platform-specific console initialization
  Windows: Stores initial console attributes and enables ANSI sequences,
  which classic consoles otherwise print as literal text
  Unix: No initialization needed (uses ANSI escape sequences) }
class procedure TConsole.InitConsole;
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Info: TConsoleScreenBufferInfo;
begin
  Info := Default(TConsoleScreenBufferInfo);
  Handle := GetStdHandle(STD_OUTPUT_HANDLE);
  if GetConsoleScreenBufferInfo(Handle, Info) then
    FDefaultAttr := Info.wAttributes
  else
    FDefaultAttr := $07;  // Default to light gray on black

  if not GetConsoleMode(Handle, FOriginalMode) then
    Exit;  // Output is redirected
  FAnsiSupported := (FOriginalMode and EnableVirtualTerminalProcessing) <> 0;
  if not FAnsiSupported then
  begin
    FModeChanged := SetConsoleMode(Handle,
      FOriginalMode or EnableVirtualTerminalProcessing);
    FAnsiSupported := FModeChanged;
  end;
{$ELSE}
begin
  // Nothing needed for ANSI terminals
  // They handle reset via ANSI escape sequence #27'[0m'
{$ENDIF}
end;

{$IFDEF WINDOWS}
{ The console mode outlives this process, so put it back. }
class procedure TConsole.RestoreConsole;
begin
  if FModeChanged then
    SetConsoleMode(GetStdHandle(STD_OUTPUT_HANDLE), FOriginalMode);
end;
{$ENDIF}

{ SetForegroundColor: Sets text color
  @param Color The color to use for text
  Platform-specific implementation:
  - Windows: Uses SetConsoleTextAttribute
  - Unix: Uses ANSI escape sequences }
class procedure TConsole.SetForegroundColor(const Color: TConsoleColor);
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Info: TConsoleScreenBufferInfo;
begin
  if not ColorsEnabled then
    Exit;
  Info := Default(TConsoleScreenBufferInfo);
  Handle := GetStdHandle(STD_OUTPUT_HANDLE);
  GetConsoleScreenBufferInfo(Handle, Info);
  SetConsoleTextAttribute(Handle, (Info.wAttributes and $F0) or Ord(Color));
{$ELSE}
begin
  if not ColorsEnabled then
    Exit;
  System.Write(AnsiColor(Color, AnsiForegroundBase));
{$ENDIF}
end;

{ SetBackgroundColor: Sets background color
  @param Color The color to use for background
  Platform-specific implementation:
  - Windows: Uses SetConsoleTextAttribute with color shifted
  - Unix: Uses ANSI escape sequences }
class procedure TConsole.SetBackgroundColor(const Color: TConsoleColor);
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Info: TConsoleScreenBufferInfo;
begin
  if not ColorsEnabled then
    Exit;
  Info := Default(TConsoleScreenBufferInfo);
  Handle := GetStdHandle(STD_OUTPUT_HANDLE);
  GetConsoleScreenBufferInfo(Handle, Info);
  SetConsoleTextAttribute(Handle, (Info.wAttributes and $0F) or (Ord(Color) shl 4));
{$ELSE}
begin
  if not ColorsEnabled then
    Exit;
  System.Write(AnsiColor(Color, AnsiBackgroundBase));
{$ENDIF}
end;

{ ResetColors: Restores default console colors
  Platform-specific:
  - Windows: Restores saved attributes
  - Unix: Uses ANSI reset sequence }
class procedure TConsole.ResetColors;
{$IFDEF WINDOWS}
var
  Handle: THandle;
begin
  if not ColorsEnabled then
    Exit;
  Handle := GetStdHandle(STD_OUTPUT_HANDLE);
  SetConsoleTextAttribute(Handle, FDefaultAttr);
{$ELSE}
begin
  if not ColorsEnabled then
    Exit;
  System.Write(#27'[0m');
{$ENDIF}
end;

{ ClearLine: Clears current line and returns cursor to start
  Uses carriage return and spaces for universal compatibility }
class procedure TConsole.ClearLine;
begin
  if AnsiEnabled then
    System.Write(#27'[2K'#13)
  else
  begin
    System.Write(#13);
    System.Write('                                                  ');
    System.Write(#13);
  end;
end;

{ MoveCursorUp: Moves cursor up specified lines
  @param Lines Number of lines to move up }
class procedure TConsole.MoveCursorUp(const Lines: Integer);
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'[', Lines, 'A');
end;

{ MoveCursorDown: Moves cursor down specified lines
  @param Lines Number of lines to move down }
class procedure TConsole.MoveCursorDown(const Lines: Integer);
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'[', Lines, 'B');
end;

{ MoveCursorLeft: Moves cursor left specified columns
  @param Columns Number of columns to move left }
class procedure TConsole.MoveCursorLeft(const Columns: Integer);
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'[', Columns, 'D');
end;

{ MoveCursorRight: Moves cursor right specified columns
  @param Columns Number of columns to move right }
class procedure TConsole.MoveCursorRight(const Columns: Integer);
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'[', Columns, 'C');
end;

{ SaveCursorPosition: Saves current cursor position
  Uses ANSI sequence that works on most terminals }
class procedure TConsole.SaveCursorPosition;
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'7');
end;

{ RestoreCursorPosition: Restores saved cursor position
  Uses ANSI sequence that works on most terminals }
class procedure TConsole.RestoreCursorPosition;
begin
  if not AnsiEnabled then
    Exit;
  System.Write(#27'8');
end;

{ Write: Outputs text without line ending
  @param Text The text to write }
class procedure TConsole.Write(const Text: string);
begin
  WriteTerminalText(Output, SanitizeTerminalText(Text));
end;

{ Write: Outputs colored text without line ending
  @param Text The text to write
  @param FgColor The color to use for the text
  Note: Automatically resets colors after writing }
class procedure TConsole.Write(const Text: string; const FgColor: TConsoleColor);
begin
  SetForegroundColor(FgColor);
  try
    Write(Text);
  finally
    ResetColors;
  end;
end;

{ WriteLn: Outputs text with line ending
  @param Text The text to write }
class procedure TConsole.WriteLn(const Text: string);
begin
  Write(Text);
  System.WriteLn;
end;

{ WriteLn: Outputs colored text with line ending
  @param Text The text to write
  @param FgColor The color to use for the text
  Note: Automatically resets colors after writing }
class procedure TConsole.WriteLn(const Text: string; const FgColor: TConsoleColor);
begin
  SetForegroundColor(FgColor);
  try
    WriteLn(Text);
  finally
    ResetColors;
  end;
end;

class procedure TConsole.WriteErrorLn(const Text: string);
begin
  Flush(Output);  // Keep both streams in order on a shared terminal
  WriteTerminalText(StdErr, SanitizeTerminalText(Text));
  System.WriteLn(StdErr);
  Flush(StdErr);
end;

class procedure TConsole.WriteErrorLn(const Text: string;
  const FgColor: TConsoleColor);
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Info: TConsoleScreenBufferInfo;
{$ENDIF}
begin
  if not ErrorColorsEnabled then
  begin
    WriteErrorLn(Text);
    Exit;
  end;

  Flush(Output);
{$IFDEF WINDOWS}
  Info := Default(TConsoleScreenBufferInfo);
  Handle := GetStdHandle(STD_ERROR_HANDLE);
  GetConsoleScreenBufferInfo(Handle, Info);
  SetConsoleTextAttribute(Handle, (Info.wAttributes and $F0) or Ord(FgColor));
  try
    WriteErrorLn(Text);
  finally
    SetConsoleTextAttribute(Handle, Info.wAttributes);
  end;
{$ELSE}
  System.WriteLn(StdErr, AnsiColor(FgColor, AnsiForegroundBase),
    SanitizeTerminalText(Text), #27'[0m');
  Flush(StdErr);
{$ENDIF}
end;

class function TConsole.ColorsEnabled: Boolean;
begin
  Result := StreamSupportsColor(
    {$IFDEF WINDOWS}STD_OUTPUT_HANDLE{$ELSE}StdOutputHandle{$ENDIF});
end;

class function TConsole.ErrorColorsEnabled: Boolean;
begin
  Result := StreamSupportsColor(
    {$IFDEF WINDOWS}STD_ERROR_HANDLE{$ELSE}StdErrorHandle{$ENDIF});
end;

class function TConsole.AnsiEnabled: Boolean;
begin
  Result := ColorsEnabled {$IFDEF WINDOWS}and FAnsiSupported{$ENDIF};
end;

initialization
  TConsole.InitConsole;
{$IFDEF WINDOWS}
finalization
  TConsole.RestoreConsole;
{$ENDIF}
end.
