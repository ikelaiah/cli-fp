unit CLI.Errors;

{$mode objfpc}{$H+}{$J-}

{ Exception types for programs built on the framework. The framework itself
  reports usage errors as text and exit codes; raise these from your own
  commands when a typed exception reads better than a plain Exception.

  Example:
    raise EInvalidParameterValueException.CreateFmt(
      'Port %d is out of range', [Port]);

  Each type inherits Create(Msg) and CreateFmt(Msg, Args) from Exception. }

interface

uses
  SysUtils;

type
  { Base type for every cli-fp exception. }
  ECLIException = class(Exception);

  { A command name or alias does not exist. }
  ECommandNotFoundException = class(ECLIException);

  { A flag is unknown, duplicated, or malformed. }
  EInvalidParameterException = class(ECLIException);

  { A required parameter has no value. }
  ERequiredParameterMissingException = class(ECLIException);

  { A value has the wrong type, format, or range. }
  EInvalidParameterValueException = class(ECLIException);

  { Command execution failed at run time. }
  ECommandExecutionException = class(ECLIException);

implementation

end.
