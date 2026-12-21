# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule Mandelbrot do
  def main([arg]) do
    n = String.to_integer(arg)
    IO.binwrite(["P4\n", arg, " ", arg, "\n"])
    for y <- 0..(n - 1), do: IO.binwrite(row(y, n))
  end

  defp row(y, n) do
    ci = -1.0 + y * 2.0 / n
    row(0, n, ci, 0, 0, [])
  end

  defp row(x, n, _ci, bits, count, acc) when x == n do
    acc = if count > 0, do: [Bitwise.bsl(bits, 8 - count) | acc], else: acc
    :erlang.list_to_binary(Enum.reverse(acc))
  end

  defp row(x, n, ci, bits, count, acc) do
    bits = Bitwise.bsl(bits, 1) + m(-1.5 + x * 2.0 / n, ci)

    if count == 7,
      do: row(x + 1, n, ci, 0, 0, [bits | acc]),
      else: row(x + 1, n, ci, bits, count + 1, acc)
  end

  defp m(cr, ci), do: m(49, cr, ci, cr, ci)

  defp m(iter, r, i, cr, ci) do
    if r * r + i * i > 4.0 do
      0
    else
      if iter > 0, do: m(iter - 1, r * r - i * i + cr, 2.0 * r * i + ci, cr, ci), else: 1
    end
  end
end
