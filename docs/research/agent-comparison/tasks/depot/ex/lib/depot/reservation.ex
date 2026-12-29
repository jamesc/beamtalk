defmodule Depot.Reservation do
  @moduledoc "Goods held for a customer. The status is :open, :expired, :cancelled or :collected."
  defstruct id: 0, customer: "", item: "", amount: 0, status: :open

  def line(r), do: "#{r.id} #{r.customer} #{r.item} #{r.amount} #{r.status}"
end
