# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule FannkuchRedux do
  def main([arg]) do
    n = String.to_integer(arg)
    {checksum, max_flips} = run(n)
    IO.puts("#{checksum}\nPfannkuchen(#{n}) = #{max_flips}")
  end

  def run(n) do
    perm = Enum.to_list(1..n)
    counts = Map.new(1..(n - 1)//1, fn i -> {i, i + 1} end)
    total = Enum.reduce(1..n, 1, &*/2)
    loop(perm, counts, 0, total, 0, 0)
  end

  defp loop(perm, counts, index, total, max, sum) do
    flips = flips(perm, 0)
    max = max(max, flips)
    sum = if rem(index, 2) == 0, do: sum + flips, else: sum - flips

    if index + 1 == total do
      {sum, max}
    else
      {perm, counts} = next(perm, counts, 1)
      loop(perm, counts, index + 1, total, max, sum)
    end
  end

  defp next([h | t], counts, r) do
    {front, back} = Enum.split(t, r)
    perm = front ++ [h | back]

    case Map.fetch!(counts, r) do
      1 -> next(perm, Map.put(counts, r, r + 1), r + 1)
      c -> {perm, Map.put(counts, r, c - 1)}
    end
  end

  defp flips([1 | _], n), do: n

  defp flips([k | _] = list, n) do
    {first, last} = Enum.split(list, k)
    flips(Enum.reverse(first) ++ last, n + 1)
  end
end
