#!/bin/sh
# Build the BT-6440 scaffolding into $1: the real beamtalk_class_builder (start_or_update/2 is
# under test; NOLOGGER makes its ?LOG_DEBUG a no-op) over a model of beamtalk_object_class
# and beamtalk_class_registry (stubs/). A second argument, `noretry`, builds the builder with
# the BT-6430/BT-6433 retries switched off (the pre-fix behaviour), to check that the tests fail.
set -e
OUT=$1; MODE=${2:-fixed}; D=$(dirname "$0"); S="$D/../apps/beamtalk_runtime"
mkdir -p "$OUT"
cp "$S/src/beamtalk_class_builder.erl" "$OUT/beamtalk_class_builder.erl"
# start_or_update/2 is exported only under TEST: export it from the copy.
sed -i 's/^-export(\[is_keyword_selector\/1,/-export([start_or_update\/2, is_keyword_selector\/1,/' "$OUT/beamtalk_class_builder.erl"
grep -q '^-export(\[start_or_update/2' "$OUT/beamtalk_class_builder.erl" || {
    echo "build_class.sh: the export line of beamtalk_class_builder.erl changed; update the sed" >&2
    exit 1
}
if [ "$MODE" = noretry ]; then
    sed -i 's/Retry =:= retry/false/g' "$OUT/beamtalk_class_builder.erl"
    grep -q 'false andalso class_gone' "$OUT/beamtalk_class_builder.erl" || {
        echo "build_class.sh: the retry guards are gone from beamtalk_class_builder.erl; update the sed" >&2
        exit 1
    }
fi
erlc -DNOLOGGER -I "$S/include" -I "$S/.." -o "$OUT" \
  "$OUT/beamtalk_class_builder.erl" "$D"/cc_class_tests.erl \
  "$D/stubs/beamtalk_object_class.erl" "$D/stubs/beamtalk_class_registry.erl"
