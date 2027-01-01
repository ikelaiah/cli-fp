unit Test_Suggestions;

{$mode objfpc}{$H+}{$J-}

interface

uses
  fpcunit;

type
  TSuggestionTests = class(TTestCase)
  published
    procedure ShortNamesRequireAnExactMatch;
    procedure ThresholdGrowsAtThreeAndSixBytes;
    procedure FirstTieWinsAndPreservesSpelling;
    procedure AdjacentSwapsCountAsOneEdit;
    procedure OnlyBetterMatchesReplaceTheFirst;
    procedure UnrelatedLengthsAreIgnored;
  end;

implementation

uses
  testregistry, CLI.Internal.Text;

procedure TSuggestionTests.ShortNamesRequireAnExactMatch;
begin
  AssertEquals('', ClosestMatch('', ['x']));
  AssertEquals('', ClosestMatch('go', []));
  AssertEquals('', ClosestMatch('go', ['do', 'goo']));
  AssertEquals('GO', ClosestMatch('go', ['GO', 'go']));
end;

procedure TSuggestionTests.ThresholdGrowsAtThreeAndSixBytes;
begin
  AssertEquals('run', ClosestMatch('ran', ['run']));
  AssertEquals('', ClosestMatch('abcde', ['abc']));
  AssertEquals('abcd', ClosestMatch('abcdef', ['abcd']));
  AssertEquals('abcdefgh', ClosestMatch('abcdef', ['abcdefgh']));
  AssertEquals('', ClosestMatch('abcdefghi', ['abcdef']));
end;

procedure TSuggestionTests.FirstTieWinsAndPreservesSpelling;
begin
  AssertEquals('Push', ClosestMatch('pUs', ['Push', 'pusH', 'bus']));
end;

procedure TSuggestionTests.AdjacentSwapsCountAsOneEdit;
begin
  AssertEquals('clone', ClosestMatch('clnoe', ['clone']));
  AssertEquals('abcdef', ClosestMatch('bacdfe', ['abcdef']));
end;

procedure TSuggestionTests.OnlyBetterMatchesReplaceTheFirst;
begin
  AssertEquals('branch', ClosestMatch('brancH', ['brands', 'brunch', 'branch']));
  AssertEquals('brunch', ClosestMatch('branch', ['brands', 'brunch', 'branc']));
end;

procedure TSuggestionTests.UnrelatedLengthsAreIgnored;
begin
  AssertEquals('status', ClosestMatch('stats', [StringOfChar('x', 10000), 'status']));
  AssertEquals('', ClosestMatch(StringOfChar('x', 10000), ['status']));
end;

initialization
  RegisterTest(TSuggestionTests);

end.
