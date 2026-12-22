#!/usr/bin/env bash
# GHCi continues after errors in :script, even with ExitFailure. Verify the
# exact four intentional diagnostic sequences and reject every unexpected output.
set -euo pipefail
cd "$(dirname "$0")"
ghci_bin=$(command -v ghci)
# Resolve the same compiler's default package environment under the caller's
# original HOME before substituting the isolated publisher HOME.
if [[ -z ${GHC_ENVIRONMENT:-} ]]; then
  discovery=$("$ghci_bin" -ignore-dot-ghci -v -e '()' 2>&1) || {
    printf '%s\n' "$discovery" >&2
    exit 1
  }
  package_env=$(printf '%s\n' "$discovery" | sed -n 's/^Loaded package environment from //p' | tail -n 1)
  if [[ -n "$package_env" ]]; then
    export GHC_ENVIRONMENT="$package_env"
  fi
fi
test_home=$(mktemp -d)
trap 'rm -rf -- "$test_home"' EXIT
if ! output=$(HOME="$test_home" "$ghci_bin" -ignore-dot-ghci -v0 -ghci-script TrioSheetTest.ghci < /dev/null 2>&1); then
  printf '%s\n' "$output" >&2
  exit 1
fi
printf '%s\n' "$output"
printf '%s\n' "$output" | awk '
  /^$/ { next }
  $0=="EXPECTED rejected candidate: UnknownCell" && state==0 { state=1; next }
  $0=="END rejected candidate: UnknownCell" && state==1 {
    if (diagnostics!=3 || !unknown || !activation || !typeCommit) bad=1
    state=2; diagnostics=0; next
  }
  $0=="EXPECTED rejected candidate: free stale alias" && state==2 { state=3; next }
  $0=="END rejected candidate: free stale alias" && state==3 {
    if (diagnostics!=3 || !staleAlias || !staleActivation || !staleCommit) bad=1
    state=4; diagnostics=0; next
  }
  state==3 && /^<interactive>:[-0-9]+:[0-9]+: error:/ {diagnostics++; next}
  state==3 && diagnostics==1 && /^    Variable not in scope:$/ {next}
  state==3 && diagnostics==1 && /^      scoreStaleCandidate[0-9]+_soundForB :: / {staleAlias++; next}
  state==3 && diagnostics==2 && /^    Variable not in scope: scoreCandidate[0-9]+_activate :: IO / {staleActivation++; next}
  state==3 && diagnostics==3 && /^    Variable not in scope: scoreCandidate[0-9]+_committed$/ {staleCommit++; next}
  state==3 && diagnostics>=1 && /^    Suggested fix: Perhaps use .scoreCandidate[0-9]+_(value_soundForB|activate|committed). \(line [0-9]+\)$/ {next}
  $0=="EXPECTED rejected candidate: bad B pattern" && state==4 { state=5; next }
  $0=="END rejected candidate: bad B pattern" && state==5 {
    if (diagnostics!=1 || !badPattern || !valueCommit) bad=1
    state=6; diagnostics=0; next
  }
  $0=="EXPECTED rejected candidate: Hush before opening another score" && state==6 { state=7; next }
  $0=="END rejected candidate: Hush before opening another score" && state==7 {
    if (diagnostics!=1 || !activeLoad || !activeCommit) bad=1
    state=8; next
  }
  state==1 && /^<interactive>:[-0-9]+:[0-9]+: error:/ {diagnostics++; next}
  state==1 && diagnostics==1 && /^    Data constructor not in scope:$/ {next}
  state==1 && diagnostics==1 && /^      UnknownCell :: / {unknown++; next}
  state==1 && diagnostics==2 && /^    Variable not in scope: scoreCandidate[0-9]+_activate :: IO / {activation++; next}
  state==1 && diagnostics==3 && /^    Variable not in scope: scoreCandidate[0-9]+_committed$/ {typeCommit++; next}
  state==1 && diagnostics>=2 && /^    Suggested fix: Perhaps use .scoreCandidate[0-9]+_(activate|committed). \(line [0-9]+\)$/ {next}
  state==5 && /^\*\*\* Exception: bad B pattern$/ {badPattern++; next}
  state==5 && badPattern==1 && /^CallStack \(from HasCallStack\):$/ {next}
  state==5 && badPattern==1 && /^  error, called at <interactive>:[-0-9]+:[0-9]+ in interactive:Ghci[0-9]+$/ {next}
  state==5 && /^<interactive>:[-0-9]+:[0-9]+: error:/ {diagnostics++; next}
  state==5 && diagnostics==1 && /^    Variable not in scope: scoreCandidate[0-9]+_committed$/ {valueCommit++; next}
  state==5 && diagnostics==1 && /^    Suggested fix: Perhaps use .scoreCandidate[0-9]+_committed. \(line [0-9]+\)$/ {next}
  state==7 && /^\*\*\* Exception: user error \(Hush before opening another score\)$/ {activeLoad++; next}
  state==7 && /^<interactive>:[-0-9]+:[0-9]+: error:/ {diagnostics++; next}
  state==7 && diagnostics==1 && /^    Variable not in scope: scoreCandidate[0-9]+_committed$/ {activeCommit++; next}
  state==7 && diagnostics==1 && /^    Suggested fix: Perhaps use .scoreCandidate[0-9]+_committed. \(line [0-9]+\)$/ {next}
  ((state==1 || state==3) && diagnostics==3 || (state==5 || state==7) && diagnostics==1) && /^    Suggested fix:$/ {next}
  ((state==1 || state==3) && diagnostics==3 || (state==5 || state==7) && diagnostics==1) && /^      Perhaps use one of these:$/ {next}
  ((state==1 || state==3) && diagnostics==3 || (state==5 || state==7) && diagnostics==1) && /^        .scoreCandidate[0-9]+_(committed|token|activate|value_committed). \(line [0-9]+\),?$/ {next}
  state==8 && $0=="[(\"Trio / A\",0,0),(\"Trio / B\",127,0)]" {state=9; next}
  state==9 && $0=="PASS passive lexical sheet, failure isolation, stale generation and native takeover" {state=10; next}
  { bad=1; print "Unexpected TrioSheetTest output: " $0 > "/dev/stderr" }
  END { if (state!=10 || bad || unknown!=1 || activation!=1 || typeCommit!=1 || staleAlias!=1 || staleActivation!=1 || staleCommit!=1 || badPattern!=1 || valueCommit!=1 || activeLoad!=1 || activeCommit!=1) exit 1 }'
