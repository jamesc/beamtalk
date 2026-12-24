# BT-4986 spike: what the FFI proxy costs a Buccaneer request

Throwaway branch, not for merge. `BT4986_SPIKE` in the compiling process picks the codegen
(`dispatch_codegen/ffi.rs`): unset = as main, `proposal` = the issue's proposal, `all` = every
call direct. `BT4986_LOG=1` prints what main's proofs say per call site.

To repeat: build this repo at main `b739421` in `/home/user/bt-base`; copy the spike build to
`bt-prop` and `bt-all` and run `beamtalk build-stdlib` in each with its `BT4986_SPIKE`
(delete `runtime/apps/beamtalk_stdlib/ebin/bt@stdlib@*.beam` first; run `mise trust`). Clone
Buccaneer 0.1.13 (`9c0d9a1`) to `bucc-base`, `bucc-prop`, `bucc-all`, without `_build`, and copy
`bench_ffi.erl` and `bench_cpu.erl` into each `bench/harness/`.

- `run.sh SIDE bench_ffi h1|h2`: proxy calls per request by call site
- `abba.sh ROUNDS`: Buccaneer's bench rows, interleaved, `ctl` = base again (`analyse.py DIR`, where
  DIR holds `raw/`; the same records are in `data/bench.jsonl`)
- `cpu.sh ROUNDS`: server scheduler time per GET, random slot order (`cpu.py FILE`)
- `micro.escript EBINS...`: ns per call, proxy against direct
