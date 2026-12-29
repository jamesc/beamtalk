defmodule Depot.Reservations do
  @moduledoc "The reservations of all customers. One that isn't collected in time expires."
  use GenServer
  @vsn 1
  require Logger
  alias Depot.{Reservation, Stock}

  defstruct all: %{}, last: 0

  def start_link(_), do: GenServer.start_link(__MODULE__, nil, name: __MODULE__)

  @doc "Answers the new reservation's number, or 0 when there is not enough."
  def reserve(item, n, customer, ms),
    do: GenServer.call(__MODULE__, {:reserve, item, n, customer, ms})

  @doc "The customer doesn't want the goods any more."
  def cancel(id), do: GenServer.call(__MODULE__, {:cancel, id})
  @doc "The customer collects the goods."
  def collect(id), do: GenServer.call(__MODULE__, {:collect, id})
  def list, do: GenServer.call(__MODULE__, :list)

  @impl true
  def init(_), do: {:ok, %__MODULE__{}}

  @impl true
  def handle_call({:reserve, item, n, customer, ms}, _from, s) do
    if Stock.hold(item, n) do
      r = %Reservation{id: s.last + 1, customer: customer, item: item, amount: n}
      Process.send_after(self(), {:expire, r.id}, ms)
      Logger.info("depot: reservation #{Reservation.line(r)}")
      {:reply, r.id, %{s | all: Map.put(s.all, r.id, r), last: r.id}}
    else
      {:reply, 0, s}
    end
  end

  def handle_call({:cancel, id}, _from, s) do
    case s.all[id] do
      nil ->
        {:reply, :unknown, s}

      %{status: :collected} ->
        {:reply, :collected, s}

      r ->
        Stock.release(r.item, r.amount)
        {:reply, :cancelled, mark(s, r, :cancelled)}
    end
  end

  def handle_call({:collect, id}, _from, s) do
    case s.all[id] do
      nil ->
        {:reply, :unknown, s}

      %{status: :open} = r ->
        Stock.take(r.item, r.amount)
        {:reply, :collected, mark(s, r, :collected)}

      r ->
        {:reply, r.status, s}
    end
  end

  def handle_call(:list, _from, s),
    do: {:reply, s.all |> Map.values() |> Enum.sort_by(& &1.id), s}

  # The time to collect the goods is over.
  @impl true
  def handle_info({:expire, id}, s) do
    case s.all[id] do
      %{status: :open} = r ->
        Stock.release(r.item, r.amount)
        {:noreply, mark(s, r, :expired)}

      _ ->
        {:noreply, s}
    end
  end

  defp mark(s, r, status) do
    Logger.info("depot: reservation #{r.id} #{status}")
    put_in(s.all[r.id], %{r | status: status})
  end
end
