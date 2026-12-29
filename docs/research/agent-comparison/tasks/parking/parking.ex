defmodule Parking do
  @moduledoc "The fee of a parking garage. Times are minutes since midnight of the first day."

  def main([file]) do
    for line <- File.stream!(file) do
      [from, to] = line |> String.split() |> Enum.map(&String.to_integer/1)
      IO.puts(fee(from, to))
    end
  end

  def fee(from, to) when to < from, do: "error"
  def fee(from, to) when to - from <= 15, do: 0

  def fee(from, to),
    do: from..(to - 1)//1440 |> Enum.map(&day(&1, min(&1 + 1440, to))) |> Enum.sum()

  # At most 24 hours, counted from the entry.
  defp day(from, to),
    do: from..(to - 1)//30 |> Enum.map(&block(rem(&1, 1440))) |> Enum.sum() |> min(1800)

  defp block(minute) when minute in 420..1139, do: 150
  defp block(_), do: 60
end
