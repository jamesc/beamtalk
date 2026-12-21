# Reference programs

What `bench/bench.py` times the Beamtalk ports against. Both sets are under the
Game's revised BSD license ([`LICENSE`](LICENSE)).

- `erlang/` — the Game's own Erlang programs, copied unchanged from
  `https://benchmarksgame-team.pages.debian.net/benchmarksgame/program/<name>-erlang-<n>.html`
  with the page markup removed:

  | Program | Game page |
  |---|---|
  | binary-trees | `binarytrees-erlang-2` |
  | fannkuch-redux | `fannkuchredux-erlang-1` |
  | fasta | `fasta-erlang-1` |
  | k-nucleotide | `knucleotide-erlang-1` |
  | mandelbrot | `mandelbrot-erlang-1` |
  | n-body | `nbody-erlang-3` |
  | pidigits | `pidigits-erlang-1` |
  | regex-redux | `regexredux-erlang-6` |
  | reverse-complement | `revcomp-erlang-1` |
  | spectral-norm | `spectralnorm-erlang-1` |

  Where the Game lists several Erlang programs I took one without comparing
  them, and all ten reproduce the Game's expected output for the small inputs.
  Most of them spread the work over every core (`rpc:pmap`, a process per row,
  a worker per pattern), which the Beamtalk ports do not.

- `elixir/` — the Game's current site has no Elixir programs, so these are
  transliterations of the Erlang ones above into idiomatic Elixir, following the
  same algorithms but single process (none of them spawns). They print what the
  Game's expected output files contain for the small inputs.
