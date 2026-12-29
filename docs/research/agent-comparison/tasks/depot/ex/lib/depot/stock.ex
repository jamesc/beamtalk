defmodule Depot.Stock do
  @moduledoc "What lies on the shelves, and how much of it is held for customers."
  use GenServer
  @vsn 1
  require Logger

  defstruct shelf: %{}, held: %{}

  def start_link(_), do: GenServer.start_link(__MODULE__, nil, name: __MODULE__)

  @doc "Goods come."
  def receive_goods(item, n), do: GenServer.call(__MODULE__, {:receive, item, n})
  def on_shelf(item), do: GenServer.call(__MODULE__, {:on_shelf, item})
  @doc "What can still be promised to a customer."
  def available(item), do: GenServer.call(__MODULE__, {:available, item})
  def items, do: GenServer.call(__MODULE__, :items)
  @doc "Holds goods for a customer. Answers false when there is not enough."
  def hold(item, n), do: GenServer.call(__MODULE__, {:hold, item, n})
  @doc "Held goods are free again."
  def release(item, n), do: GenServer.call(__MODULE__, {:release, item, n})
  @doc "Held goods leave the house."
  def take(item, n), do: GenServer.call(__MODULE__, {:take, item, n})

  @impl true
  def init(_), do: {:ok, %__MODULE__{}}

  @impl true
  def handle_call({:receive, item, n}, _from, s) do
    s = put_in(s.shelf[item], shelf(s, item) + n)
    Logger.info("depot: received #{item} #{n}")
    {:reply, shelf(s, item), s}
  end

  def handle_call({:on_shelf, item}, _from, s), do: {:reply, shelf(s, item), s}
  def handle_call({:available, item}, _from, s), do: {:reply, free(s, item), s}
  def handle_call(:items, _from, s), do: {:reply, s.shelf |> Map.keys() |> Enum.sort(), s}

  def handle_call({:hold, item, n}, _from, s) do
    if free(s, item) >= n do
      {:reply, true, put_in(s.held[item], held(s, item) + n)}
    else
      {:reply, false, s}
    end
  end

  def handle_call({:release, item, n}, _from, s) do
    s = put_in(s.held[item], held(s, item) - n)
    {:reply, free(s, item), s}
  end

  def handle_call({:take, item, n}, _from, s) do
    s = put_in(s.held[item], held(s, item) - n)
    s = put_in(s.shelf[item], shelf(s, item) - n)
    {:reply, shelf(s, item), s}
  end

  defp shelf(s, item), do: Map.get(s.shelf, item, 0)
  defp held(s, item), do: Map.get(s.held, item, 0)
  defp free(s, item), do: shelf(s, item) - held(s, item)
end
