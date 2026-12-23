#!/usr/bin/env bash
# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0
#
# Mixes of modules compiled before and after ADR 0170 in one running node.
# Run run.sh first; it leaves the modules this script loads.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
if [[ -z "${BEAMTALK:-}" ]]; then
  if command -v beamtalk >/dev/null 2>&1; then BEAMTALK=beamtalk; else BEAMTALK="$repo/dist/bin/beamtalk"; fi
fi
sysroot="$("$BEAMTALK" --print-sysroot)"
if [[ -d "$sysroot/lib/beamtalk/lib" ]]; then
  libs=("$sysroot"/lib/beamtalk/lib/*/ebin)
else
  rt="$(dirname "$sysroot")/runtime"
  libs=("$rt"/_build/default/lib/*/ebin "$rt/apps/beamtalk_stdlib/ebin")
fi
out="$here/harness/_build"
today="$here/beamtalk/_build/dev/ebin"
mkdir -p "$out/after_ebin" "$out/patched"
erlc -o "$out/after_ebin" "$out"/after/*.core

# The runtime change the mixes need: a module with an allocator, and without the
# generated `new/0` and `new/1`, can be built.
src="$repo/runtime/apps/beamtalk_runtime/src/beamtalk_class_instantiation.erl"
python3 - "$src" "$out/patched/beamtalk_class_instantiation.erl" <<'PY'
import sys
text = open(sys.argv[1]).read()
start = text.index("\nis_module_loaded_with_new(Class, Module) when")
old = "erlang:function_exported(Module, new, 0);"
at = text.index(old, start)
text = text[:at] + "(erlang:function_exported(Module, new, 0) orelse erlang:function_exported(Module, '__allocate', 0));" + text[at + len(old):]
old = "erlang:function_exported(Module, new, 1) of"
at = text.index(old, text.index("\nhandle_new_compiled(Args"))
text = text[:at] + "(erlang:function_exported(Module, new, 1) orelse erlang:function_exported(Module, '__allocate', 0)) of" + text[at + len(old):]
open(sys.argv[2], "w").write(text)
PY
# ... and the hook answers constructor names.
python3 - "$repo/runtime/apps/beamtalk_runtime/src/beamtalk_class_dispatch_self.erl" "$out/patched/beamtalk_class_dispatch_self.erl" <<'PY'
import sys
text = open(sys.argv[1]).read()
old = """undefined_class_function(Module, _ClassName, FunName, Args) ->
    error_handler:raise_undef_exception(Module, FunName, Args)."""
assert text.count(old) == 1
new = """undefined_class_function(Module, ClassName, FunName, Args) ->
    ctor_proto:undefined_constructor(Module, ClassName, FunName, Args)."""
open(sys.argv[2], "w").write(text.replace(old, new))
PY
erlc -I "$repo/runtime/apps" -I "$repo/runtime/apps/beamtalk_runtime/include" -o "$out/patched" "$out"/patched/*.erl

export BEAMTALK_NO_FILE_LOG=1
for runtime in stock patched; do
  extra=()
  [[ $runtime == patched ]] && extra=("$out/patched")
  erl -noshell -pa "${libs[@]}" ${extra[@]+"${extra[@]}"} "$today" "$out" \
    -eval "ctor_compat:run([\"$today\", \"$out/after_ebin\", \"$runtime\"]), halt()."
done
