# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule PiDigits do
  def main([arg]) do
    stream(String.to_integer(arg), 0, 1, {1, 0, 0, 1}, [])
  end

  defp comp({q, r, s, t}, {qp, rp, sp, tp}),
    do: {q * qp + r * sp, q * rp + r * tp, s * qp + t * sp, s * rp + t * tp}

  defp extr({q, r, s, t}, x), do: div(q * x + r, s * x + t)

  defp stream(n, n, _k, _z, p), do: print(n, p)

  defp stream(n, c, k, z, p) do
    y = extr(z, 3)

    if y == extr(z, 4) do
      z = comp({10, -10 * y, 0, 1}, z)

      if rem(c, 10) == 0 and c > 0 do
        print(c, p)
        stream(n, c + 1, k, z, [y])
      else
        stream(n, c + 1, k, z, [y | p])
      end
    else
      stream(n, c, k + 1, comp(z, {k, 4 * k + 2, 0, 2 * k + 1}), p)
    end
  end

  defp print(c, p) do
    digits = p |> Enum.reverse() |> Enum.join()
    pad = if rem(c, 10) == 0, do: "", else: String.duplicate(" ", 10 - rem(c, 10))
    IO.puts("#{digits}#{pad}\t:#{c}")
  end
end
