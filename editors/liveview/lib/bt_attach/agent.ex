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

  @type off_reason ::
          :not_configured | :oidc | :remote_bind | {:unknown_provider, String.t()}

  @doc "`{:on, provider}`, or `{:off, reason}`."
  @spec status() :: {:on, :claude} | {:off, off_reason()}
  def status do
    http = Application.get_env(:bt_attach, BtAttachWeb.Endpoint, [])[:http] || []

    decide(
      Application.get_env(:bt_attach, :agent),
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
