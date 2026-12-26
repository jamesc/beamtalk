# Loading a package as one batch (BT-7054)

A prototype and its measuring scripts, kept for later. Not a gate, not part of the product, and not
reviewed as such. The results and the shape of a real solution are in BT-7054.

```bash
python3 gen.py 200 /some/dir/q200 && (cd /some/dir/q200 && beamtalk build)
E=/some/dir/q200/_build/dev/ebin
erlc *.erl
L="$(echo ../../../runtime/_build/default/lib/*/ebin) ../../../runtime/apps/beamtalk_stdlib/ebin"
erl -noshell -pa $L . -s bat main -extra $E 200 single   # one by one, as today
erl -noshell -pa $L . -s bat main -extra $E 200 batch    # run twice: the first run makes the copies
erl -noshell -pa $L . -s ldp main -extra $E 200 curve
erl -noshell -pa $L . -s ct main -extra $E 200
escript ex.escript
```

The other escripts (`ld`, `pa`, `rs`) take a directory with one folder per application first
(`LIBS/*/ebin`), then `$E` and the number of classes; `pa` also takes `file`, `bin` or `count`.

- `bat.erl` compiles the `.core` files that the build leaves beside the `.beam` files, without the
  `on_load` attribute and instruction, and keeps them in `nohook2.term`.
- The facts for the class guards are recorded once, after the last class is registered. Recorded class
  by class, they change half of the guards for good: a class that is loaded but has no row yet looks gone.
- Not handled: a refused registration, a stale copy, a reload while the batch runs, and
  `code:modified_modules/0`, which lists every batch-loaded module.
