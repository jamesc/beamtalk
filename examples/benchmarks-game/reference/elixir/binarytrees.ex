# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule BinaryTrees do
  @min 4

  def main([arg]) do
    n = String.to_integer(arg)
    max = max(@min + 2, n)
    stretch = max + 1
    IO.puts("stretch tree of depth #{stretch}\t check: #{check(bottom_up(stretch))}")
    long = bottom_up(max)

    @min..max//2
    |> Enum.each(fn d ->
      iters = Bitwise.bsl(1, max - d + @min)
      IO.puts("#{iters}\t trees of depth #{d}\t check: #{sum(iters, d, 0)}")
    end)

    IO.puts("long lived tree of depth #{max}\t check: #{check(long)}")
  end

  defp sum(0, _d, acc), do: acc
  defp sum(n, d, acc), do: sum(n - 1, d, acc + check(bottom_up(d)))

  defp bottom_up(0), do: {nil, nil}
  defp bottom_up(d), do: {bottom_up(d - 1), bottom_up(d - 1)}

  defp check({nil, nil}), do: 1
  defp check({l, r}), do: 1 + check(l) + check(r)
end
