# Transliteration of the Benchmarks Game's Erlang program of the same name
# (the Game has no current Elixir programs). Revised BSD license, see ../LICENSE.

defmodule NBody do
  @pi 3.14159265358979323
  @solar_mass 4 * @pi * @pi
  @days 365.24

  def main([arg]) do
    n = String.to_integer(arg)
    bodies = offset_momentum(bodies())
    IO.puts(:erlang.float_to_binary(energy(bodies), decimals: 9))
    IO.puts(:erlang.float_to_binary(energy(advance(n, bodies)), decimals: 9))
  end

  defp bodies do
    [
      {0.0, 0.0, 0.0, 0.0, 0.0, 0.0, @solar_mass},
      {4.84143144246472090e+00, -1.16032004402742839e+00, -1.03622044471123109e-01,
       1.66007664274403694e-03 * @days, 7.69901118419740425e-03 * @days,
       -6.90460016972063023e-05 * @days, 9.54791938424326609e-04 * @solar_mass},
      {8.34336671824457987e+00, 4.12479856412430479e+00, -4.03523417114321381e-01,
       -2.76742510726862411e-03 * @days, 4.99852801234917238e-03 * @days,
       2.30417297573763929e-05 * @days, 2.85885980666130812e-04 * @solar_mass},
      {1.28943695621391310e+01, -1.51111514016986312e+01, -2.23307578892655734e-01,
       2.96460137564761618e-03 * @days, 2.37847173959480950e-03 * @days,
       -2.96589568540237556e-05 * @days, 4.36624404335156298e-05 * @solar_mass},
      {1.53796971148509165e+01, -2.59193146099879641e+01, 1.79258772950371181e-01,
       2.68067772490389322e-03 * @days, 1.62824170038242295e-03 * @days,
       -9.51592254519715870e-05 * @days, 5.15138902046611451e-05 * @solar_mass}
    ]
  end

  defp offset_momentum([{x, y, z, _, _, _, m} | t] = all) do
    {px, py, pz} =
      Enum.reduce(all, {0.0, 0.0, 0.0}, fn {_, _, _, vx, vy, vz, bm}, {px, py, pz} ->
        {px + vx * bm, py + vy * bm, pz + vz * bm}
      end)

    [{x, y, z, -px / @solar_mass, -py / @solar_mass, -pz / @solar_mass, m} | t]
  end

  defp energy(bodies), do: energy(bodies, 0.0)
  defp energy([], e), do: e

  defp energy([{x, y, z, vx, vy, vz, m} | t], e) do
    e = e + 0.5 * m * (vx * vx + vy * vy + vz * vz)

    e =
      Enum.reduce(t, e, fn {x2, y2, z2, _, _, _, m2}, ea ->
        dx = x - x2
        dy = y - y2
        dz = z - z2
        ea - m * m2 / :math.sqrt(dx * dx + dy * dy + dz * dz)
      end)

    energy(t, e)
  end

  defp advance(0, bodies), do: bodies
  defp advance(n, bodies), do: advance(n - 1, bodies |> pull() |> Enum.map(&drift/1))

  defp pull(bodies) do
    Enum.map(bodies, fn {x, y, z, vx, vy, vz, m} = b ->
      {vx, vy, vz} =
        Enum.reduce(bodies, {vx, vy, vz}, fn
          ^b, acc ->
            acc

          {x2, y2, z2, _, _, _, m2}, {vx, vy, vz} ->
            dx = x - x2
            dy = y - y2
            dz = z - z2
            d2 = dx * dx + dy * dy + dz * dz
            mag = 0.01 / (d2 * :math.sqrt(d2))
            {vx - dx * m2 * mag, vy - dy * m2 * mag, vz - dz * m2 * mag}
        end)

      {x, y, z, vx, vy, vz, m}
    end)
  end

  defp drift({x, y, z, vx, vy, vz, m}),
    do: {x + 0.01 * vx, y + 0.01 * vy, z + 0.01 * vz, vx, vy, vz, m}
end
