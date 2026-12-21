# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule Fasta do
  @im 139_968
  @ia 3877
  @ic 29_573
  @alu "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
  @iub [{"a", 0.27}, {"c", 0.12}, {"g", 0.12}, {"t", 0.27}, {"B", 0.02}, {"D", 0.02}, {"H", 0.02}, {"K", 0.02}, {"M", 0.02}, {"N", 0.02}, {"R", 0.02}, {"S", 0.02}, {"V", 0.02}, {"W", 0.02}, {"Y", 0.02}]
  @hs [{"a", 0.3029549426680}, {"c", 0.1979883004921}, {"g", 0.1975473066391}, {"t", 0.3015094502008}]

  def main([arg]) do
    n = String.to_integer(arg)
    IO.write(">ONE Homo sapiens alu\n")
    repeat(@alu, n * 2)
    IO.write(">TWO IUB ambiguity codes\n")
    seed = random(@iub, n * 3, 42)
    IO.write(">THREE Homo sapiens frequency\n")
    random(@hs, n * 5, seed)
  end

  defp repeat(alu, total), do: repeat(alu <> alu, byte_size(alu), 0, total)
  defp repeat(_, _, _, 0), do: :ok

  defp repeat(doubled, len, offset, left) do
    w = min(60, left)
    IO.write([binary_part(doubled, offset, w), "\n"])
    repeat(doubled, len, rem(offset + w, len), left - w)
  end

  defp random(_table, 0, seed), do: seed

  defp random(table, left, seed) do
    w = min(60, left)
    {line, seed} = line(table, w, [], seed)
    IO.write([line, "\n"])
    random(table, left - w, seed)
  end

  defp line(_table, 0, acc, seed), do: {Enum.reverse(acc), seed}

  defp line(table, n, acc, seed) do
    seed = rem(seed * @ia + @ic, @im)
    line(table, n - 1, [choose(table, seed / @im) | acc], seed)
  end

  defp choose([{base, _}], _), do: base
  defp choose([{base, f} | _], p) when p < f, do: base
  defp choose([{_, f} | rest], p), do: choose(rest, p - f)
end
