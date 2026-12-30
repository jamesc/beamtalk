# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent do
  @moduledoc """
  Whether this front may run a coding agent (ADR 0169 Decision 2, BT-7277).

  Off unless someone switched it on, for one person on their own machine:

      # ide.toml
      [agent]
      provider = "claude"

  or `BT_IDE_AGENT=claude`, which wins over the file (`BT_IDE_AGENT=off`
  switches it off again). It stays off whatever the setting says when the front
  has a sign-in (OIDC) or listens beyond loopback: the agent works with the
  account, the files and the programs of the person the front runs as.

  Reads the application environment only, so asking costs nothing. While the
  answer is off, no process of the agent exists and no Beamtalk code is loaded.
  """

  alias BtAttach.Agent.{Choice, ClosedFiles}
  alias BtAttach.IdeConfig

  @type off_reason ::
          :not_configured | :oidc | :remote_bind | {:unknown_provider, String.t()}

  @doc "`{:on, provider}`, or `{:off, reason}`."
  @spec status() :: {:on, :claude} | {:off, off_reason()}
  def status, do: status(Application.get_env(:bt_attach, :agent))

  @doc """
  Why the settings can only be looked at: this IDE has a sign-in, or other machines reach it. That
  has nothing to do with whether an agent is configured.
  """
  @spec only_look() :: :oidc | :remote_bind | nil
  def only_look do
    case status("claude") do
      {:on, :claude} -> nil
      {:off, reason} -> reason
    end
  end

  defp status(provider) do
    http = Application.get_env(:bt_attach, BtAttachWeb.Endpoint, [])[:http] || []

    decide(
      provider,
      Application.get_env(:bt_attach, :oidc),
      http[:ip]
    )
  end

  @doc false
  def decide(provider, _oidc, _ip) when provider in [nil, "", "off"], do: {:off, :not_configured}
  def decide(_provider, oidc, _ip) when oidc != nil, do: {:off, :oidc}

  def decide(provider, nil, ip) do
    cond do
      not BtAttachWeb.Auth.loopback?(ip) -> {:off, :remote_bind}
      provider == "claude" -> {:on, :claude}
      true -> {:off, {:unknown_provider, provider}}
    end
  end

  @turn_minutes 30

  @doc """
  The longest time that one turn may work, in milliseconds; waiting for the person does
  not count. `{:error, sentence}` for a setting that is no number of minutes.
  """
  @spec turn_ms(String.t() | nil) :: {:ok, pos_integer()} | {:error, String.t()}
  def turn_ms(setting \\ Application.get_env(:bt_attach, :agent_turn_minutes)) do
    case setting && Integer.parse(setting) do
      nil ->
        {:ok, @turn_minutes * 60_000}

      {minutes, ""} when minutes in 1..1440 ->
        {:ok, minutes * 60_000}

      _ ->
        {:error, "The agent's longest turn has to be 1 to 1440 minutes, not #{inspect(setting)}."}
    end
  end

  @doc """
  What `ide.toml` and the environment say now of the agent's work, for `BtAttach.Agent.Conversation`,
  or a sentence for what can't be meant. Read before each question, so that a change counts from
  the next message on, whoever wrote it. Whether there is an agent at all is decided at the start.

  From then on the front, too, takes the files as closed that are closed to the agent.
  """
  @spec settings() ::
          {:ok,
           %{
             turn_ms: pos_integer(),
             closed: [String.t()],
             default: Choice.t(),
             start: :confirm | :auto
           }}
          | {:error, String.t()}
  def settings do
    with {:ok, table} <- IdeConfig.agent_now(), {:ok, settings} <- checked(table) do
      Application.put_env(:bt_attach, :agent_deny_read, IdeConfig.agent_deny_read(table))
      Application.put_env(:bt_attach, :agent_settings, settings)
      {:ok, settings}
    end
  end

  @doc """
  The last settings that could be read, for a conversation that starts again while the file can't
  be. It starts in Asks first: what the file says now of Auto isn't known.
  """
  def last_settings do
    with %{} = settings <- Application.get_env(:bt_attach, :agent_settings),
         do: %{settings | start: :confirm}
  end

  @doc "As `settings/0`, only to look."
  def checked, do: with({:ok, table} <- IdeConfig.agent_now(), do: checked(table))

  # All from one state of the file: another one a moment later may close less.
  defp checked(table) do
    with :ok <- not_gone(table),
         {:ok, ms} <- turn_ms(IdeConfig.agent_turn_minutes(table)),
         {:ok, closed} <- ClosedFiles.rules(IdeConfig.agent_deny_read(table)),
         {:ok, default} <-
           Choice.default(IdeConfig.agent_model(table), IdeConfig.agent_effort(table)) do
      {:ok, %{turn_ms: ms, closed: closed, default: default, start: IdeConfig.agent_start(table)}}
    end
  end

  # An editor can empty or move the file before it writes the new one. That opens no files.
  defp not_gone(table) when table == %{} do
    if Application.get_env(:bt_attach, :agent_deny_read) in [nil, []],
      do: :ok,
      else: {:error, "ide.toml has no [agent] any more, and it closed files"}
  end

  defp not_gone(_table), do: :ok

  @doc "Why a configured agent is off, as a sentence for the log; `nil` if nobody asked for one."
  @spec describe_off(off_reason()) :: String.t() | nil
  def describe_off(:not_configured), do: nil

  def describe_off(:oidc),
    do: "The agent stays off: this front has a sign-in (OIDC), and the agent is for one person."

  def describe_off(:remote_bind),
    do: "The agent stays off: this front listens beyond this machine (BT_ATTACH_BIND_IP)."

  def describe_off({:unknown_provider, name}),
    do: "The agent stays off: #{inspect(name)} is not a known agent. The only one is \"claude\"."
end
