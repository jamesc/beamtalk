# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.WorkspacePrivateEpmdTest do
  @moduledoc """
  BT-5652 regression: the front must honour `ERL_EPMD_PORT`.

  A workspace started under a private epmd registers there, not on 4369. The
  front's `ensure_distributed/0` used to probe 4369 only, so it answered
  `{:error, :epmd_absent}` and never attached. beamtalk-uat's J7 runs under a
  private epmd (BT-5627), which is how this surfaced.

  The attach runs in a `:peer` node booted with `ERL_EPMD_PORT` (erlexec turns
  that variable into `-epmd_port`, which is what `erl_epmd` reads), against a
  target node registered on a private epmd. `async: false`: it starts an epmd
  daemon and two OS processes.
  """
  use ExUnit.Case, async: false

  @fixture_path Path.expand("../../../../tests/conformance/epmd_port_conformance.json", __DIR__)
  @external_resource @fixture_path
  @fixture @fixture_path |> File.read!() |> :json.decode()

  alias BtAttach.Workspace

  @cookie ~c"bt5652cookie"

  describe "epmd_port/0 and parse_epmd_port/1" do
    # Shared with Rust `beamtalk_workspace::epmd::parse_epmd_port`: both read
    # tests/conformance/epmd_port_conformance.json.
    for %{"name" => name, "value" => value, "port" => port} <- @fixture["cases"] do
      test "conformance: #{name}" do
        assert Workspace.parse_epmd_port(unquote(value)) == unquote(port)
      end
    end

    test "epmd_port/0 reads ERL_EPMD_PORT" do
      previous = System.get_env("ERL_EPMD_PORT")

      on_exit(fn ->
        if previous,
          do: System.put_env("ERL_EPMD_PORT", previous),
          else: System.delete_env("ERL_EPMD_PORT")
      end)

      System.put_env("ERL_EPMD_PORT", "28943")
      assert Workspace.epmd_port() == 28_943
      System.delete_env("ERL_EPMD_PORT")
      assert Workspace.epmd_port() == 4369
    end

    test "epmd_reachable?/0 probes the ERL_EPMD_PORT port" do
      {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, ip: {127, 0, 0, 1}])
      {:ok, port} = :inet.port(listener)
      on_exit(fn -> :gen_tcp.close(listener) end)

      previous = System.get_env("ERL_EPMD_PORT")

      on_exit(fn ->
        if previous,
          do: System.put_env("ERL_EPMD_PORT", previous),
          else: System.delete_env("ERL_EPMD_PORT")
      end)

      System.put_env("ERL_EPMD_PORT", Integer.to_string(port))
      assert Workspace.epmd_reachable?()
    end
  end

  describe "connect/0 under a private epmd" do
    @describetag :private_epmd
    @describetag skip: if(System.find_executable("epmd"), do: false, else: "epmd not on PATH")

    setup do
      epmd = System.find_executable("epmd")

      port = free_port()
      port_str = Integer.to_string(port)
      # `-relaxed_command_check`: the kill below runs right after the peers
      # stop, while they may still be registered; without it epmd refuses with
      # "living nodes in database" and the daemon would leak on its private port.
      {_, 0} =
        System.cmd(epmd, [
          "-port",
          port_str,
          "-address",
          "127.0.0.1",
          "-relaxed_command_check",
          "-daemon"
        ])

      on_exit(fn ->
        {out, status} = System.cmd(epmd, ["-port", port_str, "-kill"], stderr_to_stdout: true)
        assert status == 0 and out =~ ~r/killed/i, "epmd on #{port_str} was not killed: #{out}"
      end)

      suffix = System.unique_integer([:positive])
      target = "bt5652_target_#{suffix}"

      {:ok, target_peer, _} =
        :peer.start_link(%{
          args: [~c"-sname", String.to_charlist("#{target}@localhost"), ~c"-setcookie", @cookie],
          env: [{~c"ERL_EPMD_PORT", String.to_charlist(port_str)}],
          connection: :standard_io
        })

      {:ok, attach_peer, _} =
        :peer.start_link(%{
          args: Enum.flat_map(:code.get_path(), &[~c"-pa", &1]),
          env: [
            {~c"ERL_EPMD_PORT", String.to_charlist(port_str)},
            {~c"BT_WORKSPACE_NODE", String.to_charlist("#{target}@localhost")},
            {~c"BT_WORKSPACE_COOKIE", @cookie},
            # A cookie file named in this environment would win (BT-5730).
            {~c"BT_WORKSPACE_COOKIE_FILE", false}
          ],
          connection: :standard_io
        })

      on_exit(fn ->
        # The peers are linked to the test process, which has already exited by
        # now, so one may be stopping on its own; either way it is gone.
        for p <- [attach_peer, target_peer] do
          try do
            :peer.stop(p)
          catch
            :exit, _ -> :ok
          end
        end
      end)

      {:ok, attach_peer: attach_peer, port: port}
    end

    test "attaches to a workspace registered on a non-default epmd port", %{
      attach_peer: attach_peer,
      port: port
    } do
      refute port == 4369

      assert :peer.call(attach_peer, Workspace, :epmd_port, []) == port
      assert :peer.call(attach_peer, Workspace, :epmd_reachable?, [])
      assert :peer.call(attach_peer, Workspace, :connect, [], 30_000) == :ok
    end
  end

  defp free_port do
    {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, ip: {127, 0, 0, 1}])
    {:ok, port} = :inet.port(listener)
    :ok = :gen_tcp.close(listener)
    port
  end
end
