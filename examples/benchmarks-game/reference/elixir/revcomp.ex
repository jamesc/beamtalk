# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule Revcomp do
  @from "ACGTUMRWSYKVHDBNacgtumrwsykvhdbn"
  @to "TGCAAKYWSRMBDHVNTGCAAKYWSRMBDHVN"

  def main(_) do
    table = Enum.zip(String.graphemes(@from), String.graphemes(@to)) |> Map.new()

    IO.stream(:stdio, :line)
    |> Enum.map(&String.trim_trailing/1)
    |> Enum.chunk_while(
      {nil, []},
      fn
        ">" <> _ = h, {nil, []} -> {:cont, {h, []}}
        ">" <> _ = h, {hh, seq} -> {:cont, {hh, seq}, {h, []}}
        l, {h, seq} -> {:cont, {h, [l | seq]}}
      end,
      fn {h, seq} -> {:cont, {h, seq}, nil} end
    )
    |> Enum.each(fn {h, seq} ->
      if h, do: IO.puts(h)

      seq
      |> Enum.reverse()
      |> Enum.join()
      |> String.reverse()
      |> String.graphemes()
      |> Enum.map(&Map.get(table, &1, &1))
      |> Enum.chunk_every(60)
      |> Enum.each(&IO.puts/1)
    end)
  end
end
