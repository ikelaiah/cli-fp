#!/bin/bash

_repomanager_completions()
{
  local cur args out directive comp executable
  executable='./SubCommandDemo'
  cur="${COMP_WORDS[COMP_CWORD]}"
  args=("${COMP_WORDS[@]:1:COMP_CWORD-1}" "$cur")
  out=$("$executable" __complete "${args[@]}")
  directive="${out##*$'\n'}"
  COMPREPLY=()
  while IFS= read -r comp; do
    [[ -z "$comp" ]] && continue
    [[ "$comp" == "$cur"* ]] && COMPREPLY+=("$comp")
  done <<< "${out%"$directive"}"
  if (( ${#COMPREPLY[@]} == 0 )) && [[ "$directive" == :0 ]]; then
    compopt -o default 2>/dev/null || :
  fi
  return 0
}
complete -F _repomanager_completions -- 'SubCommandDemo'
complete -F _repomanager_completions -- './SubCommandDemo'
