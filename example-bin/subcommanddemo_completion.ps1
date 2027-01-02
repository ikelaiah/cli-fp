# Usage: ./SubCommandDemo.exe --completion-file-pwsh > myapp-completion.ps1
# Then in PowerShell:
#   . ./myapp-completion.ps1
# To make it permanent, add the above line to your $PROFILE
# PowerShell argument completer for SubCommandDemo.exe

$scriptBlock = {
  param($wordToComplete, $commandAst, $cursorPosition)
  $line = $commandAst.ToString()
  $words = $line -split " +" | Where-Object { $_ -ne '' }
  $argsList = @($words | Select-Object -Skip 1)
  if ($line.EndsWith(" ")) { $argsList += "" }
$cliFpExecutable = './SubCommandDemo.exe'
  $out = @(& $cliFpExecutable __complete @argsList 2>$null)
  if ($out.Count -lt 2 -or $out[-1] -notmatch "^:([0-9]+)$") { return @() }
  $directive = [int]$Matches[1]
  $results = @()
  foreach ($c in $out[0..($out.Count - 2)]) {
    # Skip empty candidates
    if ([string]::IsNullOrWhiteSpace($c)) { continue }
    # Filter by prefix
    if ([string]::IsNullOrEmpty($wordToComplete) -or $c.StartsWith($wordToComplete, [StringComparison]::CurrentCultureIgnoreCase)) {
      if (($directive -band 2) -ne 0) {
        $results += [System.Management.Automation.CompletionResult]::new($c, $c, "ParameterName", $c)
      } else {
        $results += [System.Management.Automation.CompletionResult]::new($c, $c, "ParameterValue", $c)
      }
    }
  }
  return $results
}

# Register for all common invocation patterns
Register-ArgumentCompleter -CommandName 'SubCommandDemo.exe' -ScriptBlock $scriptBlock
Register-ArgumentCompleter -CommandName 'SubCommandDemo' -ScriptBlock $scriptBlock
Register-ArgumentCompleter -CommandName './SubCommandDemo.exe' -ScriptBlock $scriptBlock
Register-ArgumentCompleter -CommandName '.\SubCommandDemo.exe' -ScriptBlock $scriptBlock
Register-ArgumentCompleter -CommandName '.\\SubCommandDemo.exe' -ScriptBlock $scriptBlock

# Try -Native flag if PowerShell 7+
if ($PSVersionTable.PSVersion.Major -ge 7) {
  Register-ArgumentCompleter -Native -CommandName 'SubCommandDemo' -ScriptBlock {
    param($wordToComplete, $commandAst, $cursorPosition)
    & $scriptBlock $wordToComplete $commandAst $cursorPosition
  }
}
