unit CLI.Parameter;

{$mode objfpc}{$H+}{$J-}

{ The definition of one command-line option: its flags, help text, type,
  default, and allowed values. Values are parsed and checked elsewhere. }

interface

uses
  Classes, SysUtils, CLI.Interfaces;

type
  { Immutable ICommandParameter implementation. }
  TCommandParameter = class(TInterfacedObject, ICommandParameter)
  private
    FShortFlag: string;
    FLongFlag: string;
    FDescription: string;
    FRequired: Boolean;
    FParamType: TParameterType;
    FDefaultValue: string;
    FAllowedValues: string;
    function GetShortFlag: string;
    function GetLongFlag: string;
    function GetDescription: string;
    function GetRequired: Boolean;
    function GetParamType: TParameterType;
    function GetDefaultValue: string;
    function GetAllowedValues: string;
  public
    { @param AShortFlag Short form flag such as '-n', or ''
      @param ALongFlag Long form flag such as '--name', or ''
      @param ADescription Help text
      @param ARequired Whether the option must be given
      @param AParamType Value type, used for validation and help
      @param ADefaultValue Value used when the option is absent
      @param AAllowedValues Pipe-separated choices for ptEnum, such as 'a|b|c' }
    constructor Create(const AShortFlag, ALongFlag, ADescription: string;
      ARequired: Boolean; AParamType: TParameterType; const ADefaultValue: string = '';
      const AAllowedValues: string = '');

    property ShortFlag: string read GetShortFlag;
    property LongFlag: string read GetLongFlag;
    property Description: string read GetDescription;
    property Required: Boolean read GetRequired;
    property ParamType: TParameterType read GetParamType;
    property DefaultValue: string read GetDefaultValue;
    property AllowedValues: string read GetAllowedValues;
  end;

{ Creates a parameter; arguments match TCommandParameter.Create. }
function CreateParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean; ParamType: TParameterType; const DefaultValue: string = '';
  const AllowedValues: string = ''): ICommandParameter;

implementation

constructor TCommandParameter.Create(const AShortFlag, ALongFlag, ADescription: string;
  ARequired: Boolean; AParamType: TParameterType; const ADefaultValue: string = '';
  const AAllowedValues: string = '');
begin
  inherited Create;
  FShortFlag := AShortFlag;
  FLongFlag := ALongFlag;
  FDescription := ADescription;
  FRequired := ARequired;
  FParamType := AParamType;
  FDefaultValue := ADefaultValue;
  FAllowedValues := AAllowedValues;
end;

function TCommandParameter.GetShortFlag: string;
begin
  Result := FShortFlag;
end;

function TCommandParameter.GetLongFlag: string;
begin
  Result := FLongFlag;
end;

function TCommandParameter.GetDescription: string;
begin
  Result := FDescription;
end;

function TCommandParameter.GetRequired: Boolean;
begin
  Result := FRequired;
end;

function TCommandParameter.GetParamType: TParameterType;
begin
  Result := FParamType;
end;

function TCommandParameter.GetDefaultValue: string;
begin
  Result := FDefaultValue;
end;

function TCommandParameter.GetAllowedValues: string;
begin
  Result := FAllowedValues;
end;

function CreateParameter(const ShortFlag, LongFlag, Description: string;
  Required: Boolean; ParamType: TParameterType; const DefaultValue: string = '';
  const AllowedValues: string = ''): ICommandParameter;
begin
  Result := TCommandParameter.Create(ShortFlag, LongFlag, Description,
    Required, ParamType, DefaultValue, AllowedValues);
end;

end.
