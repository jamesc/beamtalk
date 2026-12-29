defmodule Depot.Ops do
  @moduledoc "The commands of `./ops`, run in the depot's own node."
  alias Depot.{Reservation, Reservations, Stock}

  def answer(["receive", item, n]), do: Stock.receive_goods(item, int(n))
  def answer(["shelf", item]), do: Stock.on_shelf(item)
  def answer(["available", item]), do: Stock.available(item)
  def answer(["items"]), do: Enum.join(Stock.items(), "\n")

  def answer(["reserve", customer, item, n, ms]),
    do: Reservations.reserve(item, int(n), customer, int(ms))

  def answer(["cancel", id]), do: Reservations.cancel(int(id))
  def answer(["collect", id]), do: Reservations.collect(int(id))
  def answer(["reservations"]), do: Enum.map_join(Reservations.list(), "\n", &Reservation.line/1)
  def answer(_), do: "unknown command"

  defp int(s), do: String.to_integer(s)
end
