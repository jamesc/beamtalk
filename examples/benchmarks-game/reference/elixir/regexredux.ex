# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule RegexRedux do
  @patterns ["agggtaaa|tttaccct", "[cgt]gggtaaa|tttaccc[acg]", "a[act]ggtaaa|tttacc[agt]t",
             "ag[act]gtaaa|tttac[agt]ct", "agg[act]taaa|ttta[agt]cct", "aggg[acg]aaa|ttt[cgt]ccct",
             "agggt[cgt]aa|tt[acg]accct", "agggta[cgt]a|t[acg]taccct", "agggtaa[cgt]|[acg]ttaccct"]
  @finals [{"tHa[Nt]", "<4>"}, {"aND|caN|Ha[DS]|WaS", "<3>"}, {"a[NSt]|BY", "<2>"},
           {"<[^>]*>", "|"}, {"\\|[^|][^|]*\\|", "-"}]

  def main(_) do
    input = IO.binread(:stdio, :eof)
    # Like the Erlang program, the sections before the last two are left alone.
    [_, first, second, third] =
      input |> String.split(~r/>[^\n]*\n/) |> Enum.map(&String.replace(&1, "\n", ""))

    searched = second <> third

    for p <- @patterns do
      IO.puts("#{p} #{length(Regex.scan(Regex.compile!(p, "i"), searched))}")
    end

    final =
      Enum.reduce(@finals, searched, fn {p, r}, s -> Regex.replace(Regex.compile!(p, "i"), s, r) end)

    IO.puts("\n#{byte_size(input)}\n#{byte_size(first) + byte_size(searched)}\n#{byte_size(first) + byte_size(final)}")
  end
end
