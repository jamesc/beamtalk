#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Guard (BT-5009): known-bad patterns that have a shared replacement stay at
# zero. Every hit prints file:line and the replacement to use. A legitimate
# exception goes in scripts/ci/banned-patterns-allowlist.txt (one line:
# `<pattern-id><TAB><path><TAB><reason>`); an allowlist entry that no longer
# matches anything fails the check, so the list cannot rot.
#
# Patterns are plain extended regexes applied line by line, so they only catch
# a call written on ONE line (a chain or `try` that rustfmt/erlfmt splits across
# lines gets past `chain-any` and `try-stop`). The `rust` kind skips tests/ dirs,
# tests.rs, *_tests.rs, test_support.rs, `//` comment lines and every inline
# `#[cfg(test)] mod … {` block (it ends at the closing `}` in column 0, where
# rustfmt puts a top-level module's brace). `rust-any` scans inline test modules
# too but still skips test files. The `erl` kind scans only */test/*.erl and
# skips `%` comment lines. The `erl-src` kind (BT-5054) is the opposite: every non-test
# runtime .erl/.hrl/.escript (runtime/apps and the runtime/perf benchmarks) except the generated sentinel header, skipping `%` comment lines and
# `"""` doc-string blocks.
#
# `timer:sleep` notes are not checked here: `lint-test-hygiene.escript` rule 4 is the one
# sleep rule (BT-6340).
#
# Usage:
#   scripts/ci/lint-banned-patterns.sh               # check the repo
#   scripts/ci/lint-banned-patterns.sh --self-test   # prove each pattern fires on its fixture

set -euo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
cd "$REPO_ROOT"
ALLOWLIST="scripts/ci/banned-patterns-allowlist.txt"

# id | kind | pathspecs (space separated) | ERE | replacement  (write `%OR%` for an ERE `|`: `|` splits fields)
# Fixture lines for --self-test live in scripts/ci/fixtures/banned-patterns/<id>.{rs,erl}.
PATTERNS=(
  "send-literal|rust|crates/beamtalk-codegen/src/core_erlang|'beamtalk_message_dispatch':'send'\(|runtime_send_call (dispatch_codegen/mod.rs)"
  "send-form-call|rust-join|crates/beamtalk-codegen/src/core_erlang|\"beamtalk_message_dispatch\",[[:space:]]*\"send\"|runtime_send_doc / runtime_send_call / sequenced_runtime_send (the module literal is matched with any builder: form::call, an imported call, sequenced_runtime_call, a (module, function) tuple)"
  "raw-op-json|rust|crates/beamtalk-cli/src crates/beamtalk-mcp/src crates/beamtalk-lsp/src|\"op\"[[:space:]]*:|RequestBuilder (beamtalk-repl-protocol)"
  "catch-error-map|erl|runtime/apps|error:#\{error[[:space:]]*:=|?assertBtError macro family (beamtalk_test_assert.hrl)"
  "unique-integer|erl|runtime/apps|erlang:unique_integer\(|beamtalk_test_unique:id/0 / atom/1"
  "build-literal|rust|crates|\"_build\"|BuildLayout (beamtalk-core/src/build_layout.rs)"
  "putenv-home|erl|runtime/apps|os:putenv\(\"HOME\"|beamtalk_test_fs:with_tmp_home/1"
  "boot-compiler|erl|runtime/apps|ensure_all_started\(compiler\)|beamtalk_test_boot:compiler/0"
  "self-name|rust|crates/beamtalk-core/src|\.name == \"self\"|Expression::is_self()"
  "chain-any|rust-any|crates/beamtalk-core/src|superclass_chain\(.*\)\.any\(|is_subclass_of"
  "sentinel-key-literal|erl-src|runtime/apps runtime/perf|'(\\\$beamtalk_class%OR%__class_mod__%OR%__skip_initialize__)'|?BT_CLASS_TAG_KEY / ?BT_CLASS_MOD_KEY / ?BT_SKIP_INITIALIZE_KEY (beamtalk_sentinel_tags.hrl, generated from sentinel_tags.rs)"
  "raw-home-env|rust-any|crates/beamtalk-cli/src|(set_var%OR%remove_var)\([[:space:]]*\"BEAMTALK_HOME\"|BeamtalkPaths::for_root (a test home) or Env::from_pairs (beamtalk-cli/src/env.rs): a process-wide set_var/remove_var of BEAMTALK_HOME redirects every concurrent test's home (BT-5272, BT-6056)"
  "author-pdict-read|erl-src|runtime/apps|erlang:get\\('\\\$beamtalk_author%OR%'\\\$beamtalk_changelog_|take the author / warnings as an argument or result (beamtalk_refactor_support:author()); resolve the calling process's author once, where the edit enters, with beamtalk_refactor_support:current_author_context/0, and pass it on (ADR 0157; BT-5931). The caller's context is snapshotted by the one helper beamtalk_workspace_install_job:context_keys/0"
  "bare-git-command|rust|crates/beamtalk-cli/src|Command::new\(\"git\"\)|commands/git_exec.rs (BT-6039): run, run_local, run_network and clone give every git call GIT_TERMINAL_PROMPT=0, a deadline and one error shape. Test setup in test modules, test_support.rs and tests/ is exempt"
  "env-read-in-commands|rust|crates/beamtalk-cli/src/commands|std::env::(var%OR%var_os%OR%vars%OR%vars_os)\(%OR%Env::from_process\(%OR%beamtalk_env::(home_dir%OR%beamtalk_root_dir)\(%OR%dirs::home_dir\(%OR%beamtalk_workspace::(beamtalk_root_dir%OR%workspaces_base_dir)\(|take an &Env / &BeamtalkPaths argument (beamtalk-cli/src/env.rs): main resolves the environment once and hands it down (BT-6056). Tests build the value directly (Env::from_pairs, BeamtalkPaths::for_root) and set no process variable. Every command group is converted, so a new read fails the lint"
  "bare-erl-command|rust|crates|Command::new\(\"erl(\.exe)?\"\)|beamtalk_process::erl::ErlCommand (BT-6055): probe, eval_probe, node, detached_workspace_node and build_worker give every erl one program resolution, one epmd/crash-dump pin and one environment policy. Test setup in test modules and tests/ is exempt"
  "str-type-param|rust|crates/beamtalk-core/src/semantic_analysis/type_checker/validation crates/beamtalk-core/src/semantic_analysis/type_checker/inference crates/beamtalk-core/src/semantic_analysis/type_checker/shape_assignability.rs crates/beamtalk-core/src/semantic_analysis/trait_expansion.rs crates/beamtalk-core/src/semantic_analysis/protocol_registry.rs|([(,]%OR%[[:space:]]{4})[[:space:]]*(type_name%OR%type_text%OR%type_str%OR%declared_type%OR%declared_ty%OR%value_type%OR%value_ty%OR%expected_type%OR%actual_type%OR%expected_ty%OR%actual_ty%OR%param_type%OR%arg_type)[[:space:]]*:[[:space:]]*&[[:space:]]*(str%OR%EcoString)\b|take the structured type (InferredType, or DeclaredType before the boundary) and read its variant: a type judged from its text re-parses what the parser already read (ADR 0161). A parameter that is a class name for a method lookup is named *_class and comes from InferredType::selector_class()"
  "text-test-on-type-name|rust|crates/beamtalk-core/src/semantic_analysis/type_checker/validation crates/beamtalk-core/src/semantic_analysis/type_checker/inference crates/beamtalk-core/src/semantic_analysis/type_checker/shape_assignability.rs crates/beamtalk-core/src/semantic_analysis/trait_expansion.rs crates/beamtalk-core/src/semantic_analysis/protocol_registry.rs|\.(contains\('[%OR%]'\)%OR%starts_with\('#'\)%OR%starts_with\(\"#\"\))|match the type: a union is InferredType::Union / DeclaredType::Union, a symbol singleton is InferredType::Singleton / DeclaredType::Singleton, not a '|' or '#' in a name (ADR 0161)"
  "raw-term-text|erl-src-join|runtime/apps|chars_to_binary\\([[:space:]]*io_lib:format\\([[:space:]]*\"[^\"]*~[0-9]*t?[pPwW]|beamtalk_error:format_text/2 or term_text/1 (BT-6812): a quoted term may hold a value with a secret field, which these redact. This lint sees only this spelling: with iolist_to_binary or a bare io_lib:format, call beamtalk_value_redaction:redact/1 yourself"
  "latin1-format|erl-src|runtime/apps|~[-0-9.*]*s|~ts: ~s raises badarg on a list or atom with a character above U+00FF and garbles a UTF-8 binary. For plain ASCII data ~ts prints the same, so there is no reason to keep ~s"
  "latin1-format-rust|rust|crates|(io%OR%io_lib):(format%OR%fwrite)\(.*~[-0-9.*]*s|~ts in the Erlang text the CLI runs or generates: ~s raises badarg on a list or atom with a character above U+00FF and garbles a UTF-8 binary"
  "bytes-of-chars|erl-src-join|runtime/apps|(iolist%OR%list)_to_binary\([[:space:]]*io_lib:format\([[:space:]]*\"[^\"]*~[-0-9.*]*t|beamtalk_error:chars_to_binary/1 or format_text/2: ~ts and ~tp give code points, and iolist_to_binary raises badarg on one above U+00FF and writes one below it as a Latin-1 byte"
  "module-new-call|erl-src|runtime/apps|\b[A-Z][A-Za-z0-9_]*:new\(%OR%(apply%OR%function_exported)\([[:space:]]*[A-Z][A-Za-z0-9_]*,[[:space:]]*new\b|send new or new: to the class, or beamtalk_class_instantiation:default_instance/1 where the generated constructor is meant (ADR 0170): a module's new says nothing about whose constructor a send runs"
  "try-stop|erl|runtime/apps|try[[:space:]]+gen_server:stop|beamtalk_test_proc:stop/1 or beamtalk_test_class:stop/1"
)

# Emit `file:line:text` for every scannable line of the given files (NUL list
# on stdin). $1 = rust|erl|rust-any (rust-any keeps inline test modules in scope; test files are still skipped).
scan_files() {
  xargs -0 awk -v kind="$1" '
    FNR == 1 { intest = 0; pend = 0; indoc = 0 }
    {
      t = $0; sub(/^[ \t]+/, "", t)
      if (kind != "erl" && kind != "rust-any") {
        if (pend && t !~ /^#\[/) { if (t ~ /^(pub(\([a-z]+\))? )?mod [A-Za-z0-9_]+ *\{/) intest = 1; pend = 0 }
        if (t == "#[cfg(test)]") pend = 1
        if (intest && t == "}" && $0 ~ /^}/) { intest = 0; next }
        if (intest) next
      }
      if (kind == "erl-src") {
        n = gsub(/"""/, "&", t)
        if (indoc) { if (n % 2 == 1) indoc = 0; next }
        if (n % 2 == 1) { indoc = 1; next }
      }
      if (kind == "erl" || kind == "erl-src") { if (t ~ /^%/) next } else if (t ~ /^\/\//) next
      print FILENAME ":" FNR ":" $0
    }'
}

# Files for a pattern: tracked, right extension, no test code for non-test kinds.
files_for() { # kind pathspecs...
  local kind="$1"; shift
  local ext='\.rs$'; [[ "$kind" == erl ]] && ext='/test/[^/]*\.erl$'
  [[ "$kind" == erl-src ]] && ext='\.(erl|hrl|escript)$'
  local specs=("$@")
  if [[ "$kind" == erl-src ]]; then
    git ls-files -z -- "${specs[@]}" | { grep -z -E "$ext" || true; } |
      { grep -z -v -E '(/test/|/beamtalk_sentinel_tags\.hrl$)' || true; }
  elif [[ "$kind" == rust ]]; then
    git ls-files -z -- "${specs[@]}" | { grep -z -E "$ext" || true; } |
      { grep -z -v -E '(/tests/|/tests\.rs$|_tests\.rs$|/test_support\.rs$)' || true; }
  else
    git ls-files -z -- "${specs[@]}" | { grep -z -E "$ext" || true; }
  fi
}

# Kinds `rust-join` and `erl-src-join` (scanned like `rust` / `erl-src`): each line is matched together with the two lines
# after it, so a call split across lines is still seen. Reported at its first line.
join_lines() { # $1 = regex; the match must start on the first of the joined lines
  RE="$1" awk '
    { n++; line[n] = $0; match($0, /^[^:]+:[0-9]+:/); pre[n] = substr($0, 1, RLENGTH); file[n] = substr(pre[n], 1, index(pre[n], ":") - 1) }
    END {
      re = ENVIRON["RE"]
      for (i = 1; i <= n; i++) {
        out = line[i]
        for (j = i + 1; j <= i + 2 && j <= n && file[j] == file[i]; j++) {
          t = substr(line[j], length(pre[j]) + 1); sub(/^[ \t]+/, "", t); out = out " " t
        }
        if (match(out, re) && RSTART > length(pre[i]) && RSTART <= length(line[i])) print line[i]
      }
    }'
}

# stdin: NUL file list; $1 = scan kind; $2 = regex. Prints matching file:line:text.
match_lines() {
  if [[ "$1" == *-join ]]; then scan_files "${1%-join}" | join_lines "$2" || true
  else scan_files "$1" | grep -E -- ":[0-9]+:.*($2)" || true; fi
}

self_test() {
  local fail=0 spec id kind specs re repl fx
  for spec in "${PATTERNS[@]}"; do
    IFS='|' read -r id kind specs re repl <<<"$spec"; re="${re//%OR%/|}"
    fx=$(ls scripts/ci/fixtures/banned-patterns/"$id".* 2>/dev/null | head -1 || true)
    if [[ -z "$fx" ]]; then echo "❌ no fixture for pattern '$id'"; fail=1; continue; fi
    local skind="$kind"; [[ "$fx" == *.erl && "$kind" != erl-src* ]] && skind=erl
    if [[ -z "$(printf '%s\0' "$fx" | match_lines "$skind" "$re")" ]]; then
      echo "❌ pattern '$id' did not fire on $fx"; fail=1
    fi
  done
  local out
  # erl-src: the doc-string and comment lines in the fixture are skipped, the code line is the one hit.
  # send-form-call (rust-join): every spelling in the fixture is flagged, whatever builds the call.
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/send-form-call.rs | match_lines rust-join "\"beamtalk_message_dispatch\",[[:space:]]*\"send\"")"
  [[ "$(grep -c . <<<"$out")" -eq 5 ]] || { echo "❌ send-form-call must flag all 5 fixture spellings (form::call, imported call, sequenced_runtime_call, tuple, one-line):"; echo "$out"; fail=1; }
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/sentinel-key-literal.erl | match_lines erl-src "'(\\\$beamtalk_class|__class_mod__|__skip_initialize__)'")"
  [[ "$(grep -c . <<<"$out")" -eq 1 ]] || { echo "❌ sentinel-key-literal must flag only the code line (want exactly 1 hit):"; echo "$out"; fail=1; }
  # raw-term-text (erl-src-join): the one-line and the split call are flagged, a `~ts` text is not.
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/raw-term-text.erl | match_lines erl-src-join 'chars_to_binary\([[:space:]]*io_lib:format\([[:space:]]*"[^"]*~[0-9]*t?[pPwW]')"
  [[ "$(grep -c . <<<"$out")" -eq 2 ]] || { echo "❌ raw-term-text must flag exactly the 2 calls that write a term:"; echo "$out"; fail=1; }
  # latin1-format (erl-src): each spelling of `~s` with a width is flagged; `~ts` and a comment are not.
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/latin1-format.erl | match_lines erl-src '~[-0-9.*]*s')"
  [[ "$(grep -c . <<<"$out")" -eq 3 ]] || { echo "❌ latin1-format must flag exactly the 3 calls with a ~s:"; echo "$out"; fail=1; }
  # bytes-of-chars (erl-src-join): the one-line and the split call are flagged, an ASCII-only format is not.
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/bytes-of-chars.erl | match_lines erl-src-join '(iolist|list)_to_binary\([[:space:]]*io_lib:format\([[:space:]]*"[^"]*~[-0-9.*]*t')"
  [[ "$(grep -c . <<<"$out")" -eq 2 ]] || { echo "❌ bytes-of-chars must flag exactly the 2 calls that format code points:"; echo "$out"; fail=1; }
  # Test-region and comment filtering for Rust scopes.
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/send-literal-in-test-mod.rs scripts/ci/fixtures/banned-patterns/send-literal-in-test-mod-attrs.rs | match_lines rust "'beamtalk_message_dispatch':'send'\\(")"
  [[ -z "$out" ]] || { echo "❌ test-module / comment lines were not skipped:"; echo "$out"; fail=1; }
  out="$(printf '%s\0' scripts/ci/fixtures/banned-patterns/send-literal-after-test-mod.rs | match_lines rust "'beamtalk_message_dispatch':'send'\\(")"
  [[ "$(grep -c . <<<"$out")" -eq 1 ]] || { echo "❌ production code after a mid-file test module must be scanned (want exactly 1 hit):"; echo "$out"; fail=1; }
  [[ $fail -eq 0 ]] && echo "✅ banned-patterns self-test: ${#PATTERNS[@]} patterns detected"
  return $fail
}

if [[ "${1:-}" == "--self-test" ]]; then self_test; exit $?; fi

fail=0
used=$'\n' # `id<TAB>file` lines; no associative array: macOS has bash 3.2
report() { # id file:line:text replacement
  local id="$1" hit="$2" repl="$3" file="${2%%:*}"
  if awk -F'\t' -v id="$id" -v f="$file" '$1 == id && $2 == f { found = 1 } END { exit !found }' \
      <(grep -v '^#' "$ALLOWLIST" 2>/dev/null || true); then
    used+="$id	$file"$'\n'
    return
  fi
  echo "❌ [$id] $hit"
  echo "   use: $repl"
  fail=1
}

for spec in "${PATTERNS[@]}"; do
  IFS='|' read -r id kind specs re repl <<<"$spec"; re="${re//%OR%/|}"
  fk="${kind%-any}"; fk="${fk%-join}"
  # shellcheck disable=SC2086
  hits="$(files_for "$fk" $specs | match_lines "$kind" "$re")"
  while IFS= read -r hit; do
    [[ -n "$hit" ]] && report "$id" "$hit" "$repl"
  done <<<"$hits"
done

# Stale allowlist entries.
if [[ -f "$ALLOWLIST" ]]; then
  while IFS=$'\t' read -r id file reason; do
    [[ -z "$id" || "$id" == \#* ]] && continue
    if [[ -z "$reason" ]]; then echo "❌ allowlist entry '$id $file' has no reason"; fail=1; fi
    if [[ "$used" != *$'\n'"$id	$file"$'\n'* ]]; then
      echo "❌ stale allowlist entry (matches nothing, delete it): $id	$file"
      fail=1
    fi
  done <"$ALLOWLIST"
fi

if [[ $fail -ne 0 ]]; then
  echo "Banned patterns found. Exceptions go in $ALLOWLIST with a reason."
  exit 1
fi
echo "✅ No banned patterns (${#PATTERNS[@]} patterns)"
