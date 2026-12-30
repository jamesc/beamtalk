defmodule BtAttach.Application do
  # See https://hexdocs.pm/elixir/Application.html
  # for more information on OTP Applications
  @moduledoc false

  use Application

  require Logger

  @impl true
  def start(_type, _args) do
    # BT-5730: take a BT_WORKSPACE_COOKIE value out of the OS environment
    # before anything starts a child process that would inherit it.
    BtAttach.Workspace.adopt_cookie_env()

    # BT-5065: the operator explicitly allowed a non-loopback bind with no auth.
    # Say so on every boot.
    if ip = Application.get_env(:bt_attach, :unauthenticated_remote_bind) do
      Logger.warning(
        "BT_IDE_ALLOW_UNAUTHENTICATED is set: listening on #{:inet.ntoa(ip)} with NO " <>
          "authentication — anyone who can reach this port can run code in the workspace",
        domain: [:beamtalk, :liveview]
      )
    end

    children = [
      BtAttachWeb.Telemetry,
      {DNSCluster, query: Application.get_env(:bt_attach, :dns_cluster_query) || :ignore},
      {Phoenix.PubSub, name: BtAttach.PubSub},
      # Per-tab workspace-session registry (BT-2410 Wave 4): owns the
      # resume/cleanup lifecycle that lets a reconnecting LiveView re-bind to its
      # tab's existing session and reaps sessions for tabs that close. Started
      # before the Endpoint so it is available to the first connected mount.
      BtAttach.SessionRegistry,
      # Logout revocation list for the cookie session (BT-5108).
      BtAttach.RevokedSessions,
      # Short-lived background tasks a LiveView starts but must not own, so they
      # outlive a replaced task or a closed tab: a test run's `cancel_tests`
      # (BT-5826).
      {Task.Supervisor, name: BtAttach.TaskSupervisor}
    ]

    children = in_order(children, agent_children(BtAttach.Agent.status()), BtAttachWeb.Endpoint)

    # See https://hexdocs.pm/elixir/Supervisor.html
    # for other strategies and supported options
    opts = [strategy: :one_for_one, name: BtAttach.Supervisor]

    with {:ok, pid} <- Supervisor.start_link(children, opts) do
      # Desktop broker handoff (BT-4398): a broker-spawned front binds PORT=0
      # and reports the port it actually got. A failed report fails the start,
      # so the broker sees an exit instead of waiting for a file that never
      # appears. No-op unless BT_ATTACH_PORT_FILE is set.
      case BtAttach.PortReport.maybe_write(BtAttachWeb.Endpoint) do
        :ok ->
          {:ok, pid}

        {:error, reason} ->
          Supervisor.stop(pid)
          {:error, reason}
      end
    end
  end

  # The agent uses what is in `first`, from its start on, and a page asks for the agent. So
  # the Endpoint, which starts to serve requests, comes last.
  @doc false
  def in_order(first, agent, endpoint), do: first ++ agent ++ [endpoint]

  # The agent's two processes, and only while the agent is switched on (BT-7277).
  defp agent_children({:on, _provider}) do
    with {:ok, ms} <- BtAttach.Agent.turn_ms(),
         {:ok, closed} <- BtAttach.Agent.ClosedFiles.rules(),
         {:ok, default} <- BtAttach.Agent.Choice.default() do
      opts = [
        turn_ms: ms,
        closed: closed,
        default: default,
        choice_file: BtAttach.Agent.Choice.path(),
        start: BtAttach.IdeConfig.agent_start(),
        settings: &BtAttach.Agent.settings/0,
        last: &BtAttach.Agent.last_settings/0,
        trusted: &BtAttach.IdeConfig.agent_mcp_trusted/0,
        servers: &BtAttach.Agent.Servers.configured/0,
        guide: &BtAttach.Agent.Guide.configured/0,
        switch_guide: &BtAttach.Agent.Guide.switch/1,
        kept: &BtAttach.Agent.Kept.dir/0
      ]

      [BtAttach.Agent.Runtime, {BtAttach.Agent.Conversation, opts}]
    else
      # Not with another limit, other rules or another model than someone asked for.
      {:error, sentence} -> raise sentence
    end
  end

  defp agent_children({:off, reason}) do
    if sentence = BtAttach.Agent.describe_off(reason) do
      Logger.warning(sentence, domain: [:beamtalk, :liveview])
    end

    []
  end

  # Tell Phoenix to update the endpoint configuration
  # whenever the application is updated.
  @impl true
  def config_change(changed, _new, removed) do
    BtAttachWeb.Endpoint.config_change(changed, removed)
    :ok
  end
end
