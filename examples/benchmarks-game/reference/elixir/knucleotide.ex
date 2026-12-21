# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule KNucleotide do
  def main(_) do
    seq = read_three()
    freq(seq, 1)
    IO.puts("")
    freq(seq, 2)
    IO.puts("")
    for p <- ~w(GGT GGTA GGTATT GGTATTTTAATT GGTATTTTAATTTATAGT) do
      IO.puts("#{Map.get(counts(seq, byte_size(p)), p, 0)}\t#{p}")
    end
  end

  defp read_three do
    IO.stream(:stdio, :line)
    |> Enum.drop_while(&(not String.starts_with?(&1, ">THREE")))
    |> Enum.drop(1)
    |> Enum.take_while(&(not String.starts_with?(&1, ">")))
    |> Enum.map(&String.trim_trailing/1)
    |> Enum.join()
    |> String.upcase()
  end

  defp counts(seq, k) do
    last = byte_size(seq) - k

    Enum.reduce(0..last//1, %{}, fn i, acc ->
      Map.update(acc, binary_part(seq, i, k), 1, &(&1 + 1))
    end)
  end

  defp freq(seq, k) do
    total = byte_size(seq) - k + 1

    counts(seq, k)
    |> Enum.sort_by(fn {key, c} -> {-c, key} end)
    |> Enum.each(fn {key, c} ->
      IO.puts("#{key} #{:erlang.float_to_binary(c * 100.0 / total, decimals: 3)}")
    end)
  end
end
