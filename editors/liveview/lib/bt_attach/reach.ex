# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Reach do
  @moduledoc """
  Whether this front is for the person at this machine only, or can be reached from
  another one. What acts with that person's own sign-ins is off on a front that others
  can reach: the agent (`BtAttach.Agent`) and the push (BT-7484).
  """

  @type beyond :: :oidc | :remote_bind

  @doc "Why this front is not for this machine only, or nil if it is."
  @spec beyond() :: beyond() | nil
  def beyond do
    http = Application.get_env(:bt_attach, BtAttachWeb.Endpoint, [])[:http] || []
    beyond(Application.get_env(:bt_attach, :oidc), http[:ip])
  end

  @doc """
  `beyond/0` for the sign-in `oidc` and the address `ip` that the front listens on. An
  address that is not set counts as beyond, since the server then listens on every one.
  """
  @spec beyond(term(), :inet.ip_address() | term()) :: beyond() | nil
  def beyond(oidc, _ip) when oidc != nil, do: :oidc
  def beyond(nil, ip), do: if(BtAttachWeb.Auth.loopback?(ip), do: nil, else: :remote_bind)
end
