# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule SpectralNorm do
  def main([arg]) do
    n = String.to_integer(arg)
    u = List.duplicate(1.0, n)
    {u, v} = Enum.reduce(1..10, {u, u}, fn _, {u, _} -> v = at_au(u, n); {at_au(v, n), v} end)
    {vbv, vv} = Enum.zip_reduce(u, v, {0.0, 0.0}, fn a, b, {s, t} -> {s + a * b, t + b * b} end)
    IO.puts(:erlang.float_to_binary(:math.sqrt(vbv / vv), decimals: 9))
  end

  defp at_au(u, n), do: times(times(u, n, false), n, true)

  defp times(u, n, transposed) do
    for i <- 0..(n - 1) do
      u |> Enum.with_index() |> Enum.reduce(0.0, fn {uj, j}, sum ->
        sum + uj * if(transposed, do: a(j, i), else: a(i, j))
      end)
    end
  end

  defp a(i, j), do: 1.0 / (div((i + j) * (i + j + 1), 2) + i + 1)
end
