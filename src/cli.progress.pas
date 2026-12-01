unit CLI.Progress;

{$mode objfpc}{$H+}{$J-}

{ This unit provides progress indicator functionality for CLI applications.
  It includes two types of progress indicators:
  - Spinner: Shows an animated spinner for indeterminate progress
  - Progress Bar: Shows a progress bar for determinate progress
  
  The unit is designed to be flexible and easy to use, with support for
  different spinner styles and customizable progress bar widths. }

interface

uses
  Classes, SysUtils, CLI.Interfaces, CLI.Console, CLI.Internal.Text;

const
  MaxProgressBarWidth = 200;

type
  { Spinner styles }
  TSpinnerStyle = (
    ssDots,    // ⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏
    ssLine,    // -\|/
    ssCircle,  // ◐◓◑◒
    ssSquare,  // ◰◳◲◱
    ssArrow,   // ←↖↑↗→↘↓↙
    ssBounce,  // ⠁⠂⠄⠂
    ssBar      // ▏▎▍▌▋▊▉█▊▋▌▍▎▏
  );

  { TProgressIndicator - Base class for progress indicators
    Implements the IProgressIndicator interface and provides common
    functionality for both spinner and progress bar indicators.
    
    Usage:
    - Call Start to begin the progress indication
    - Call Update to update the display
    - Call Stop to end the progress indication }
  TProgressIndicator = class(TInterfacedObject, IProgressIndicator)
  protected
    FActive: Boolean;           // Tracks whether the indicator is currently active
    FLastRenderLength: Integer; // Last rendered line length for proper overwrite

    function ComposeText(const BaseText, ACaption: string): string; virtual;
    procedure RenderText(const Text: string); virtual;

    { Writes the sanitized text of one rendered line }
    procedure WriteContent(const Text: string); virtual;
  public
    constructor Create; virtual;

    { Starts the progress indication
      After calling Start, the indicator will be displayed when Update is called }
    procedure Start; virtual;
    
    { Stops the progress indication and moves to the next line
      Should be called when the operation is complete }
    procedure Stop; virtual;
    
    { Updates the progress display
      @param Progress For spinner, ignored. For progress bar, current progress value
      @param ACaption Optional status text shown next to indicator output }
    procedure Update(const Progress: Integer; const ACaption: string = ''); virtual; abstract;
  end;

  { TSpinner - Animated spinner progress indicator
    Shows an animated spinner that rotates through a sequence of characters
    to indicate that an operation is in progress.
    
    Usage:
    - Create with desired style
    - Call Start to begin animation
    - Call Update regularly to animate
    - Call Stop when complete }
  TSpinner = class(TProgressIndicator)
  private
    FStyle: TSpinnerStyle;     // Current spinner style
    FFrame: Integer;           // Current frame in the animation
    FFrames: array of string;  // Animation frames for current style
  protected
    procedure WriteContent(const Text: string); override;
  public
    { Creates a new spinner with specified style
      @param AStyle The visual style to use for the spinner }
    constructor Create(const AStyle: TSpinnerStyle); reintroduce;
    
    { Updates the spinner animation
      @param Progress Ignored for spinner (used for interface compatibility)
      @param ACaption Optional status text shown next to the spinner frame }
    procedure Update(const Progress: Integer; const ACaption: string = ''); override;
  end;

  { TProgressBar - Visual progress bar indicator
    Shows a progress bar that fills based on the current progress
    relative to a total value.
    
    Usage:
    - Create with total value and optional width
    - Call Start to begin display
    - Call Update with current progress
    - Call Stop when complete }
  TProgressBar = class(TProgressIndicator)
  private
    FTotal: Integer;         // Total value for 100% progress
    FWidth: Integer;         // Width of the progress bar in characters
    FLastProgress: Integer;  // Last displayed progress to avoid unnecessary updates
    FLastCaption: string;    // Last caption to allow redraw when only text changes
  public
    { Creates a new progress bar
      @param ATotal Total value representing 100% progress
      @param AWidth Width of the progress bar in characters (default 10) }
    constructor Create(const ATotal: Integer; const AWidth: Integer = 10); reintroduce;
    
    { Updates the progress bar display
      @param Progress Current progress value (0 to FTotal)
      Note: Updates only when progress percentage changes }
    procedure Update(const Progress: Integer; const ACaption: string = ''); override;
  end;

{ Helper functions to create progress indicators }

{ Creates a new spinner progress indicator
  @param Style The visual style for the spinner (default ssLine)
  @return IProgressIndicator interface for the created spinner }
function CreateSpinner(const Style: TSpinnerStyle = ssLine): IProgressIndicator;

{ Creates a new progress bar indicator
  @param Total The total value representing 100% progress
  @param Width The width of the progress bar in characters (default 10)
  @return IProgressIndicator interface for the created progress bar }
function CreateProgressBar(const Total: Integer; const Width: Integer = 10): IProgressIndicator;

implementation

uses
  {$IFDEF WINDOWS}Windows, {$ENDIF}StrUtils;

{ Writes a UTF-8 symbol. A Windows console receives it as UTF-16, because Write
  would convert it through code pages that rarely contain such symbols. }
procedure WriteSymbol(const Symbol: string);
{$IFDEF WINDOWS}
var
  Handle: THandle;
  Mode, Written: DWORD;
  Wide: UnicodeString;
begin
  Handle := TTextRec(Output).Handle;
  if GetConsoleMode(Handle, Mode) then
  begin
    Wide := UTF8Decode(Symbol);
    Flush(Output);
    WriteConsoleW(Handle, PWideChar(Wide), Length(Wide), Written, nil);
    Exit;
  end;
{$ELSE}
begin
{$ENDIF}
  Write(Symbol);
end;

{ TProgressIndicator }

constructor TProgressIndicator.Create;
begin
  inherited Create;
  FActive := False;
  FLastRenderLength := 0;
end;

function TProgressIndicator.ComposeText(const BaseText, ACaption: string): string;
begin
  Result := BaseText;
  if ACaption <> EmptyStr then
    Result := Result + ' ' + ACaption;
end;

procedure TProgressIndicator.RenderText(const Text: string);
var
  SanitizedText: string;
  CurrentLength: Integer;
begin
  SanitizedText := SanitizeTerminalText(Text);
  CurrentLength := Length(SanitizedText);
  Write(#13);
  WriteContent(SanitizedText);
  if CurrentLength < FLastRenderLength then
    Write(StringOfChar(' ', FLastRenderLength - CurrentLength));
  FLastRenderLength := CurrentLength;
  Flush(Output);
end;

procedure TProgressIndicator.WriteContent(const Text: string);
begin
  Write(Text);
end;

procedure TProgressIndicator.Start;
begin
  FActive := True;
  FLastRenderLength := 0;
end;

procedure TProgressIndicator.Stop;
begin
  FActive := False;
  WriteLn;  // Move to next line after stopping
  FLastRenderLength := 0;
end;

{ TSpinner }

constructor TSpinner.Create(const AStyle: TSpinnerStyle);
begin
  inherited Create;
  FStyle := AStyle;
  FFrame := 0;
  
  // Initialize animation frames based on style
  case FStyle of
    ssDots:
      FFrames := ['⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏'];
    ssLine:
      FFrames := ['-', '\', '|', '/'];
    ssCircle:
      FFrames := ['◐', '◓', '◑', '◒'];
    ssSquare:
      FFrames := ['◰', '◳', '◲', '◱'];
    ssArrow:
      FFrames := ['←', '↖', '↑', '↗', '→', '↘', '↓', '↙'];
    ssBounce:
      FFrames := ['⠁', '⠂', '⠄', '⠂'];
    ssBar:
      FFrames := ['▏', '▎', '▍', '▌', '▋', '▊', '▉', '█', '▊', '▋', '▌', '▍', '▎', '▏'];
  end;
end;

procedure TSpinner.WriteContent(const Text: string);
var
  Frame: string;
begin
  Frame := FFrames[FFrame];
  if not StartsStr(Frame, Text) then
  begin
    inherited WriteContent(Text);
    Exit;
  end;
  WriteSymbol(Frame);
  Write(Copy(Text, Length(Frame) + 1, MaxInt));
end;

procedure TSpinner.Update(const Progress: Integer; const ACaption: string);
var
  DisplayText: string;
begin
  if not FActive then Exit;
  
  DisplayText := ComposeText(FFrames[FFrame], ACaption);
  RenderText(DisplayText);
  FFrame := (FFrame + 1) mod Length(FFrames);  // Move to next frame
end;

{ TProgressBar }

constructor TProgressBar.Create(const ATotal: Integer; const AWidth: Integer = 10);
begin
  inherited Create;
  FTotal := ATotal;
  FWidth := AWidth;
  if FWidth < 0 then
    FWidth := 0
  else if FWidth > MaxProgressBarWidth then
    FWidth := MaxProgressBarWidth;
  FLastProgress := -1;  // Initialize to invalid progress to force first update
  FLastCaption := EmptyStr;
end;

procedure TProgressBar.Update(const Progress: Integer; const ACaption: string);
var
  Percentage: Integer;
  FilledWidth: Integer;
  EffectiveWidth: Integer;
  ProgressText: string;
begin
  if not FActive then Exit;
  
  // Calculate current percentage
  if FTotal <= 0 then
    Percentage := 0
  else
    Percentage := Round((Progress / FTotal) * 100);
  if Percentage < 0 then
    Percentage := 0
  else if Percentage > 100 then
    Percentage := 100;
  
  // Skip update only if neither percentage nor caption changed
  if (Percentage = FLastProgress) and (ACaption = FLastCaption) then
    Exit;
    
  FLastProgress := Percentage;
  FLastCaption := ACaption;
  
  // Calculate filled portion of bar
  EffectiveWidth := FWidth;
  FilledWidth := Round((Percentage / 100) * EffectiveWidth);
  
  // Create progress bar text: [====    ] XX%
  ProgressText := Format('[%-*.*s] %3d%%', [
    EffectiveWidth,   // Total width
    EffectiveWidth,   // Width for string formatting
    StringOfChar('=', FilledWidth) + StringOfChar(' ', EffectiveWidth - FilledWidth),
    Percentage
  ]);

  RenderText(ComposeText(ProgressText, ACaption));
end;

{ Helper functions }

function CreateSpinner(const Style: TSpinnerStyle): IProgressIndicator;
begin
  Result := TSpinner.Create(Style);
end;

function CreateProgressBar(const Total: Integer; const Width: Integer): IProgressIndicator;
begin
  Result := TProgressBar.Create(Total, Width);
end;

end.
