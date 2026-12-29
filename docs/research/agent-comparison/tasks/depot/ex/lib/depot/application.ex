defmodule Depot.Application do
  @moduledoc "Starts the depot."
  use Application

  @impl true
  def start(_type, _args) do
    children = [Depot.Stock, Depot.Reservations] ++ live_tool()
    Supervisor.start_link(children, strategy: :one_for_one, name: Depot.Supervisor)
  end

  # The live tool for agents, only when DEPOT_LIVE holds a port.
  defp live_tool do
    case System.get_env("DEPOT_LIVE") do
      nil -> []
      port -> [{Bandit, plug: Tidewave, port: String.to_integer(port), startup_log: false}]
    end
  end
end
