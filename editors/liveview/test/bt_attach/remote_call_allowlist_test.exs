# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.RemoteCallAllowlistTest do
  @moduledoc """
  The guard rail of the one-operation-layer epic (BT-5200, BT-5201).

  Every LiveView capability is meant to reach the workspace through
  `beamtalk_repl_ops` (the operation layer) or `beamtalk_repl_subscriptions`
  (the push-stream facade), never by calling a runtime module directly or by
  signalling one of its processes. This test parses every source file under
  `lib/` (an AST walk, so comments and docs are ignored) and fails when it finds
  a remote call that targets a `module:function` outside `@allowlist` below, or
  any other way of reaching another node.

  `@allowlist` is the closed-out set (BT-5206): the operation layer
  (`beamtalk_repl_ops`, including the one session API), the subscription facade
  (`beamtalk_repl_subscriptions`) and nothing else. Every entry is `:permanent`;
  the migration issues that once annotated entries (BT-5202 to BT-5205) have
  landed and deleted theirs. A new direct call fails here, and an entry nothing
  calls any more fails here as stale.

  `docs/development/surface-parity.md` § "LiveView direct runtime calls"
  carries the same table with what each call does; the last test pins the two
  together.

  What is walked: every `.ex` file, every `.heex` template, and every `~H`
  template inside an `.ex` file (each compiled with the LiveView tag engine, so
  the Elixir in its attributes and blocks is walked like any other code). No
  file under `lib/` is left out.

  What counts as a remote call, and is checked against `@allowlist`:

    * `rpc(:mod, :fun, ...)`, the `BtAttach.Workspace` transport helper;
    * `:erpc.call/cast` and `:rpc.call/cast` naming their target;
    * any call or capture of a `:beamtalk_*` module, and
      `:erlang.make_fun(:mod, :fun, arity)`;
    * an external fun capture (`&:mod.fun/n`) passed to `rpc/…`;
    * `apply/3` and `Kernel.apply/3` with a literal module, read as a call of
      that module.

  Forbidden outright, because no allowlist entry can vouch for them (BT-5728):

    * any other `:erpc.*` / `:rpc.*` call, and `Node.spawn*`;
    * dynamic dispatch and spawning through `:erlang` (`apply`, `spawn*`);
    * signals and messages that can reach another node's processes:
      `Process.exit/2`, `Process.send/3`, `Process.send_after/3,4` to a
      `{name, node}` destination, `:erlang.send*` / `:erlang.exit`,
      `send/2` and `Kernel.send/2` to a `{name, node}` destination, and any
      `GenServer` call, cast or stop whose server is a `{name, node}` tuple;
    * any call of `:gen_server`, `:gen_statem`, `:gen` or `:proc_lib`.

  A call whose **module** the walker cannot read is rejected: a module held in
  a variable (`mod = :erpc; mod.call(...)`), a module computed by an arbitrary
  call, or `apply/3` with a non-literal module. The exceptions are the
  configured-client seams in `@dynamic_receivers`, each of which resolves to a
  module under `lib/` (whose own calls this test walks) or a Phoenix endpoint.

  A call whose **function** is a variable (`rpc(:beamtalk_git, fun, [])`) has no
  allowlist entry it could match, so it is rejected too.

  The walker does not follow values: `send(pid, msg)` to a pid held in a
  variable, or a `GenServer.call(server, ...)` whose server is a variable, is not
  flagged, because a pid or name cannot be told local or remote from the source.
  """
  use ExUnit.Case, async: true

  # {module, function, class, :permanent}
  #
  # class: :operation_layer | :subscription | :encoding
  # The fourth element stays `:permanent`: an entry that is not permanent is a
  # leftover direct call, which is migrated to an operation, not listed.
  @allowlist [
    # The operation layer and the subscription facade: where every call ends up.
    {:beamtalk_repl_ops, :request, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :render, :encoding, :permanent},
    {:beamtalk_repl_subscriptions, :subscribe, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :unsubscribe, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :unsubscribe_all, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :subscribe_object, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :unsubscribe_object, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :subscribe_crashes, :subscription, :permanent},
    {:beamtalk_repl_subscriptions, :subscribe_test_runs, :subscription, :permanent},

    # Starting a session, attaching its owner, reading its live bindings and
    # probing it are not wire ops (the session does not exist yet; BT-2369 removed
    # `bindings`). `beamtalk_repl_ops` is the one implementation both transports call.
    {:beamtalk_repl_ops, :start_session, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :attach_session, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :session_bindings, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :session_bind, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :session_alive, :operation_layer, :permanent},
    # As `session_bind`: the object is a live term, which no parameter of a wire op can be
    # (BT-7578).
    {:beamtalk_repl_ops, :session_send, :operation_layer, :permanent},

    # Lending an object to the agent: it is a term of the Inspector (BT-7371).
    {:beamtalk_repl_ops, :lend, :operation_layer, :permanent},

    # No wire op, so that `beamtalk-mcp` is not offered it (BT-7386).
    {:beamtalk_repl_ops, :crashes, :operation_layer, :permanent},
    # Nor this one, which brings live pids along (BT-7572).
    {:beamtalk_repl_ops, :running, :operation_layer, :permanent},

    # What a person ran is for no other client, so there is no operation (BT-7376).
    {:beamtalk_repl_ops, :keep_run, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :kept_runs, :operation_layer, :permanent},
    {:beamtalk_repl_ops, :forget_runs, :operation_layer, :permanent}
  ]

  # Calls whose module is not a literal but is known: `{file, receiver source}`
  # and why it is safe. A receiver that is not listed is a violation.
  @dynamic_receivers %{
    # The configured workspace client (`:bt_attach, :workspace_client`): by
    # default `BtAttach.Workspace`, whose calls this test walks; a test stub
    # otherwise.
    {"bt_attach/facade.ex", "client()"} => :workspace_client,
    {"bt_attach_web/live/workspace_session.ex", "ws_client()"} => :workspace_client,
    {"bt_attach_web/controllers/readiness_controller.ex", "workspace_client()"} =>
      :workspace_client,
    # The configured OIDC provider (`:bt_attach, :oidc_provider`), by default
    # `BtAttach.Oidc.Assent`, under `lib/`.
    {"bt_attach/oidc.ex", "impl()"} => :oidc_provider,
    # The application's Phoenix endpoint module, passed in by `BtAttach.Application`.
    {"bt_attach/port_report.ex", "endpoint"} => :phoenix_endpoint
  }

  # Calls of the Beamtalk runtime the front starts in its own node for the agent
  # (ADR 0169 Decision 2): local calls, not remote ones, so no operation could
  # stand for them. Allowed in the file named only, which must not reach the
  # workspace itself: a test below checks that.
  @own_runtime_calls %{
    {"bt_attach/agent/runtime.ex", {:beamtalk_module_activation, :activate_ebin}} => :local,
    {"bt_attach/agent/runtime.ex", {:beamtalk_class_registry, :class_exists}} => :local,
    {"bt_attach/agent/backend.ex", {:beamtalk_class_dispatch, :class_send}} => :local,
    {"bt_attach/agent/backend.ex", {:beamtalk_message_dispatch, :send}} => :local
  }

  @lib Path.expand("../../lib", __DIR__)
  @inventory Path.expand("../../../../docs/development/surface-parity.md", __DIR__)

  # The transport helpers' own definitions are the one place `:erpc.call/5` may
  # be spelled out; they take the target as variables.
  @transport_file "workspace.ex"
  @transport_helpers [:rpc, :erpc]

  @gen_modules [:gen_server, :gen_statem, :gen, :proc_lib]
  @erlang_forbidden [
    :apply,
    :spawn,
    :spawn_link,
    :spawn_monitor,
    :spawn_opt,
    :send,
    :send_nosuspend,
    :exit
  ]
  @genserver_targeted [:call, :cast, :stop, :multi_call, :abcast]

  describe "remote calls from lib/" do
    test "every remote call targets an allowlisted module:function" do
      violations =
        for {file, {kind, target, line} = call} <- remote_calls(), not permitted?(call, file) do
          "#{Path.relative_to(file, @lib)}:#{line}  #{explain(kind, target)}"
        end

      assert violations == [],
             """
             LiveView made a remote call outside the operation layer:

               #{Enum.join(violations, "\n  ")}

             Route the capability through `beamtalk_repl_ops:request/3` (add an operation
             where the table lacks one) or the subscription facade. Do not extend
             @allowlist for a new call; see BT-5200 and docs/development/surface-parity.md.
             """
    end

    test "no allowlist entry is stale: each is still called" do
      used =
        for {_file, {:call, {m, f}, _line}} <- remote_calls(), reduce: MapSet.new() do
          acc -> MapSet.put(acc, {m, f})
        end

      stale =
        for {m, f, _class, issue} <- @allowlist, not MapSet.member?(used, {m, f}) do
          "#{m}:#{f} (#{inspect(issue)})"
        end

      assert stale == [],
             "allowlist entries nothing calls any more, delete them: #{inspect(stale)}"
    end

    test "no dynamic-receiver exemption is stale: each is still used" do
      used =
        for {file, {:dynamic_receiver, receiver, _line}} <- remote_calls(),
            into: MapSet.new(),
            do: {Path.relative_to(file, @lib), receiver}

      stale = for {key, _why} <- @dynamic_receivers, not MapSet.member?(used, key), do: key

      assert stale == [],
             "@dynamic_receivers entries nothing uses, delete them: #{inspect(stale)}"
    end

    test "the agent's own runtime is called locally, and no exemption is stale" do
      files = for {{file, _target}, :local} <- @own_runtime_calls, uniq: true, do: file

      used =
        for {path, {kind, target, line}} <- remote_calls(),
            file = Path.relative_to(path, @lib),
            file in files do
          assert kind == :call and Map.has_key?(@own_runtime_calls, {file, target}),
                 "#{file}:#{line} calls something else than the front's own runtime"

          {file, target}
        end

      assert Enum.sort(Enum.uniq(used)) == Enum.sort(Map.keys(@own_runtime_calls))
      for file <- files, do: refute(File.read!(Path.join(@lib, file)) =~ ~r/:erpc|:rpc|rpc\(/)
    end

    test "every entry is the operation layer or the subscription facade (BT-5206)" do
      for {m, f, class, issue} <- @allowlist do
        assert class in [:operation_layer, :subscription, :encoding]

        assert issue == :permanent,
               "#{m}:#{f} is not permanent (#{inspect(issue)}): migrate the call to an operation"

        assert m in [:beamtalk_repl_ops, :beamtalk_repl_subscriptions],
               "#{m}:#{f} is not the operation layer or the subscription facade"
      end

      keys = Enum.map(@allowlist, fn {m, f, _c, _i} -> {m, f} end)
      assert keys == Enum.uniq(keys)
    end

    test "every source file under lib/ is walked" do
      walked = MapSet.new(source_files())

      all =
        @lib
        |> Path.join("**/*")
        |> Path.wildcard()
        |> Enum.filter(&File.regular?/1)
        |> MapSet.new()

      assert MapSet.difference(all, walked) |> Enum.to_list() == []
      assert Enum.any?(walked, &String.ends_with?(&1, ".heex"))
    end

    test "the walker itself catches a direct call (guards the guard)" do
      src = """
      defmodule Fake do
        def a, do: rpc(:beamtalk_new_module, :thing, [])
        def b, do: :erpc.call(node(), :lists, :map, [], 1)
        def c, do: :beamtalk_other.go()
        def e, do: rpc(:erlang, :make_fun, [&:beamtalk_cap.fun/1])
        def f, do: :erlang.make_fun(:beamtalk_mf, :run, 1)
        def g, do: rpc(:beamtalk_git, fun, [])
        def h, do: :rpc.multicall([node()], :m, :f, [])
        def i, do: Node.spawn(node(), fn -> :ok end)
        def k, do: erpc(:beamtalk_direct_erpc, :go, [], 1, true)

        # The transport helper's own body takes its target as variables.
        defp erpc(mod, fun, args), do: :erpc.call(node(), mod, fun, args, 1)
        # rpc(:beamtalk_in_comment, :x, [])
        @doc "rpc(:beamtalk_in_doc, :x, [])"
        def j, do: :ok
      end
      """

      found =
        src
        |> calls_in("workspace.ex")
        |> Enum.map(fn {kind, target, _line} -> {kind, target} end)

      assert {:call, {:beamtalk_new_module, :thing}} in found
      assert {:call, {:lists, :map}} in found
      assert {:call, {:beamtalk_other, :go}} in found
      assert {:call, {:beamtalk_cap, :fun}} in found
      assert {:call, {:beamtalk_mf, :run}} in found
      assert {:call, {:beamtalk_git, :dynamic}} in found
      assert {:call, {:beamtalk_direct_erpc, :go}} in found
      assert {:forbidden, ":rpc.multicall"} in found
      assert {:forbidden, "Node.spawn"} in found
      refute Enum.any?(found, &match?({:dynamic_module, _}, &1))

      refute Enum.any?(found, fn {_k, t} ->
               t in [{:beamtalk_in_comment, :x}, {:beamtalk_in_doc, :x}]
             end)

      # ...and the same helper body anywhere else is a violation, as is a module
      # that is not a literal atom.
      assert [{:dynamic_module, :unknown, _}] =
               calls_in("def d, do: rpc(some_module(), :f, [])", "other.ex")

      assert Enum.any?(
               calls_in("defp erpc(m, f, a), do: :erpc.call(node(), m, f, a, 1)", "other.ex"),
               &match?({:dynamic_module, _, _}, &1)
             )

      # A variable function is never permitted, even on an allowlisted module.
      refute permitted?(:call, {:beamtalk_repl_ops, :dynamic}, allowed_set())
    end

    # BT-5728: each form below reaches another node outside the operation
    # layer. Every one must be reported; before BT-5728 none of them was.
    test "signals, messages, gen calls, apply and variable modules are caught" do
      cases = [
        {"Process.exit(pid, :kill)", {:forbidden, "Process.exit"}},
        {"Process.send(pid, :hi, [])", {:forbidden, "Process.send"}},
        {"Process.send_after({:beamtalk_x, n}, :hi, 1)",
         {:forbidden, "Process.send_after to a {name, node} destination"}},
        {":erlang.send(pid, :hi)", {:forbidden, ":erlang.send"}},
        {":erlang.exit(pid, :kill)", {:forbidden, ":erlang.exit"}},
        {"send({:beamtalk_repl_server, n}, :stop)",
         {:forbidden, "send to a {name, node} destination"}},
        {"Kernel.send({:beamtalk_repl_server, n}, :stop)",
         {:forbidden, "send to a {name, node} destination"}},
        {"GenServer.call({:beamtalk_repl_server, n}, :stop)",
         {:forbidden, "GenServer.call to a {name, node} server"}},
        {"GenServer.cast({:beamtalk_x, n}, :go)",
         {:forbidden, "GenServer.cast to a {name, node} server"}},
        {"GenServer.stop({:beamtalk_x, n})",
         {:forbidden, "GenServer.stop to a {name, node} server"}},
        {":gen_server.call({:beamtalk_x, n}, :go)", {:forbidden, ":gen_server.call"}},
        {":gen_server.stop(pid)", {:forbidden, ":gen_server.stop"}},
        {":gen_statem.call(pid, :go)", {:forbidden, ":gen_statem.call"}},
        {"Kernel.apply(:erpc, :call, [n, :m, :f, []])", {:forbidden, ":erpc.call via apply"}},
        {"apply(:rpc, :call, [n, :m, :f, []])", {:forbidden, ":rpc.call via apply"}},
        {"apply(:beamtalk_x, :go, [])", {:call, {:beamtalk_x, :go}}},
        {"apply(mod, :go, [])", {:dynamic_module, :unknown}},
        {"mod = :erpc\nmod.call(n, :m, :f, [])", {:dynamic_receiver, "mod"}},
        {"helper().call(n, :m, :f, [])", {:dynamic_receiver, "helper()"}}
      ]

      for {body, expected} <- cases do
        src = "defmodule Fake do\n  def go(pid, n, mod) do\n    #{body}\n  end\nend\n"
        found = src |> calls_in("other.ex") |> Enum.map(fn {k, t, _l} -> {k, t} end)

        assert expected in found,
               "#{body} was not reported as #{inspect(expected)}: #{inspect(found)}"

        refute Enum.all?(found, &permitted?(elem(&1, 0), elem(&1, 1), allowed_set()))
      end
    end

    test "local, field and allowlisted forms are not reported" do
      src = """
      defmodule Fake do
        def a(socket), do: socket.assigns.x
        def b, do: Process.send_after(self(), :tick, 10)
        def c(pid), do: send(pid, :hi)
        def d(server), do: GenServer.call(server, :x)
        def e(f), do: f.(1)
        def g, do: apply(__MODULE__, :a, [nil])
        def h, do: rpc(:beamtalk_repl_ops, :request, [])
      end
      """

      found = calls_in(src, "other.ex")

      assert Enum.all?(found, fn {k, t, _l} -> permitted?(k, t, allowed_set()) end),
             inspect(found)
    end

    test "templates are walked: a .heex body and a ~H sigil" do
      heex = """
      <div phx-click="x">{Process.exit(@pid, :kill)}</div>
      <%= :beamtalk_x.go() %>
      """

      found = heex |> heex_calls_in("t.html.heex") |> Enum.map(fn {k, t, _l} -> {k, t} end)
      assert {:forbidden, "Process.exit"} in found
      assert {:call, {:beamtalk_x, :go}} in found

      src = ~S'''
      defmodule Fake do
        use Phoenix.Component
        def c(assigns), do: ~H"<p>{:erpc.call(node(), :m, :f, [], 1)}</p>"
      end
      '''

      assert {:call, {:m, :f}} in (src
                                   |> calls_in("other.ex")
                                   |> Enum.map(&Tuple.delete_at(&1, 2)))
    end

    # The old test-runner Stop (BT-5189) killed the remote `:erpc` worker its task
    # monitored. That code must fail this test (BT-5728).
    test "the old Stop, which signalled the workspace worker, is reported" do
      src = """
      defmodule Fake do
        def kill_remote_workers(task_pid) do
          case Process.info(task_pid, :monitors) do
            {:monitors, monitors} ->
              for {:process, pid} <- monitors, is_pid(pid), node(pid) != node() do
                Process.exit(pid, :kill)
              end

              :ok

            nil ->
              :ok
          end
        end
      end
      """

      assert [{:forbidden, "Process.exit", _}] = calls_in(src, "test_runner.ex")
    end
  end

  describe "inventory table (docs/development/surface-parity.md)" do
    test "has one row per allowlist entry with the same migrating issue" do
      rows = inventory_rows()

      expected =
        for {m, f, _class, issue} <- @allowlist, into: %{} do
          {"#{m}:#{f}", issue_label(issue)}
        end

      assert Map.keys(rows) |> Enum.sort() == Map.keys(expected) |> Enum.sort(),
             "surface-parity.md inventory rows and @allowlist disagree"

      for {target, issue} <- expected do
        assert rows[target] == issue,
               "#{target}: table says #{inspect(rows[target])}, allowlist says #{issue}"
      end
    end
  end

  defp issue_label(:permanent), do: "permanent"
  defp issue_label(issue), do: issue

  # `| \`mod:fun\` | class | what | covered by | migrating issue |` rows under the
  # inventory heading.
  defp inventory_rows do
    md = File.read!(@inventory)
    [_, section] = String.split(md, "### LiveView direct runtime calls", parts: 2)
    section = section |> String.split(~r/\n##+ /, parts: 2) |> hd()

    for line <- String.split(section, "\n"),
        [_, target, rest] <- [Regex.run(~r/^\|\s*`([a-z_]+:[a-z_]+)`\s*\|(.*)$/, line)],
        into: %{} do
      cells = rest |> String.split("|", trim: true) |> Enum.map(&String.trim/1)

      issue =
        cells |> List.last() |> String.replace(~r/[^A-Za-z0-9\-]/, " ") |> String.split() |> hd()

      {target, issue}
    end
  end

  defp allowed_set, do: MapSet.new(@allowlist, fn {m, f, _class, _issue} -> {m, f} end)

  # A call whose function is a variable has no allowlist entry: a target the
  # allowlist cannot read is not vouched for (BT-5205 removed the last such call).
  # A dynamic receiver is permitted only where `@dynamic_receivers` lists it.
  defp permitted?(:call, {m, f}, allowed), do: MapSet.member?(allowed, {m, f})
  defp permitted?(_kind, _target, _allowed), do: false

  defp permitted?({:dynamic_receiver, receiver, _line}, file),
    do: Map.has_key?(@dynamic_receivers, {Path.relative_to(file, @lib), receiver})

  defp permitted?({:call, target, _line}, file) do
    Map.has_key?(@own_runtime_calls, {Path.relative_to(file, @lib), target}) or
      permitted?(:call, target, allowed_set())
  end

  defp permitted?({kind, target, _line}, _file), do: permitted?(kind, target, allowed_set())

  defp explain(:call, {m, f}), do: "#{m}:#{f} is not on the allowlist"
  defp explain(:dynamic_module, _), do: "remote call to a module that is not a literal atom"

  defp explain(:dynamic_receiver, receiver),
    do: "call on `#{receiver}`, a module this test cannot read (not in @dynamic_receivers)"

  defp explain(:forbidden, what), do: "#{what} outside the operation layer"

  # ── AST walk ─────────────────────────────────────────────────────────────

  defp source_files do
    Path.wildcard(Path.join(@lib, "**/*.ex")) ++ Path.wildcard(Path.join(@lib, "**/*.heex"))
  end

  # Every remote call in `lib/`, except the dynamic receivers `@dynamic_receivers`
  # vouches for (kept, as `{:dynamic_receiver, …}`, for the staleness check).
  defp remote_calls do
    for file <- source_files(),
        call <- file |> File.read!() |> file_calls_in(file) do
      {file, call}
    end
  end

  defp file_calls_in(source, file) do
    if String.ends_with?(file, ".heex"),
      do: heex_calls_in(source, file),
      else: calls_in(source, file)
  end

  # Returns `[{kind, target, line}]` for every remote call in `source`.
  defp calls_in(source, file) do
    source
    |> Code.string_to_quoted!(file: file)
    |> ast_calls(Path.basename(file))
  end

  # A `.heex` template, compiled by the LiveView tag engine into the Elixir it
  # renders (attribute values, `{...}` and `<%= %>` blocks included).
  defp heex_calls_in(source, file) do
    source
    |> compile_heex(file, 1)
    |> ast_calls(Path.basename(file))
  end

  defp compile_heex(source, file, line) do
    Phoenix.LiveView.TagEngine.compile(source,
      file: file,
      line: line,
      caller: %{__ENV__ | module: __MODULE__, function: {:render, 1}},
      tag_handler: Phoenix.LiveView.HTMLEngine
    )
  end

  defp ast_calls(ast, basename) do
    ast
    |> drop_transport_helpers(basename)
    |> Macro.prewalk([], fn node, acc -> {node, collect(node, acc, basename)} end)
    |> elem(1)
    |> Enum.reverse()
  end

  # The helper's body spells `:erpc.call(node, mod, fun, ...)` with variables.
  defp drop_transport_helpers(ast, @transport_file) do
    Macro.prewalk(ast, fn
      {:defp, _, [{name, _, args}, _body]} when name in @transport_helpers and is_list(args) ->
        :ok

      node ->
        node
    end)
  end

  defp drop_transport_helpers(ast, _file), do: ast

  # A `~H` template inside an `.ex` file: its Elixir is a string until compiled.
  defp collect({:sigil_H, meta, [{:<<>>, _, [template]}, _mods]}, acc, basename)
       when is_binary(template) do
    Enum.reverse(template |> compile_heex(basename, meta[:line] || 1) |> ast_calls(basename)) ++
      acc
  end

  # The transport's own local `erpc/5`, called directly, is as remote as `rpc/…`.
  defp collect({:erpc, meta, [mod, fun | _]}, acc, _), do: [target(mod, fun, meta) | acc]

  # BtAttach.Workspace's local `rpc/2..4` transport call.
  defp collect({:rpc, meta, [mod, fun | rest]}, acc, _) do
    captures = for arg <- rest, cap <- captures_in(arg), do: {:call, cap, meta[:line]}
    [target(mod, fun, meta) | captures] ++ acc
  end

  # `apply(mod, fun, args)` / `Kernel.apply(mod, fun, args)`: a call of `mod`.
  # `apply(__MODULE__, …)` is local.
  defp collect({:apply, meta, [mod, fun, _args]}, acc, _), do: apply_target(mod, fun, meta, acc)

  defp collect({{:., _, [{:__aliases__, _, [:Kernel]}, :apply]}, meta, [mod, fun, _]}, acc, _),
    do: apply_target(mod, fun, meta, acc)

  # `send({name, node}, msg)`: a message to a registered process on any node.
  defp collect({:send, meta, [dest, _msg]}, acc, _) when tuple_size(dest) == 2,
    do: [{:forbidden, "send to a {name, node} destination", meta[:line]} | acc]

  defp collect({{:., _, [{:__aliases__, _, [:Kernel]}, :send]}, meta, [dest, _]}, acc, _)
       when tuple_size(dest) == 2,
       do: [{:forbidden, "send to a {name, node} destination", meta[:line]} | acc]

  # Signals and messages to a pid that may be remote.
  defp collect({{:., _, [{:__aliases__, _, [:Process]}, fun]}, meta, _}, acc, _)
       when fun in [:exit, :send],
       do: [{:forbidden, "Process.#{fun}", meta[:line]} | acc]

  defp collect({{:., _, [{:__aliases__, _, [:Process]}, :send_after]}, meta, [dest | _]}, acc, _)
       when tuple_size(dest) == 2,
       do: [{:forbidden, "Process.send_after to a {name, node} destination", meta[:line]} | acc]

  defp collect({{:., _, [{:__aliases__, _, [:GenServer]}, fun]}, meta, [dest | _]}, acc, _)
       when fun in @genserver_targeted and tuple_size(dest) == 2,
       do: [{:forbidden, "GenServer.#{fun} to a {name, node} server", meta[:line]} | acc]

  defp collect({{:., _, [gen, fun]}, meta, _}, acc, _) when gen in @gen_modules,
    do: [{:forbidden, ":#{gen}.#{fun}", meta[:line]} | acc]

  # `:erpc.call(node, mod, fun, ...)` / `:rpc.call(node, mod, fun, ...)`: the
  # module and function are args 2 and 3. Anything else on those modules is
  # unrecognised and rejected.
  defp collect({{:., _, [rpc_mod, call]}, meta, [_node, mod, fun | _]}, acc, _)
       when rpc_mod in [:erpc, :rpc] and call in [:call, :cast] do
    [target(mod, fun, meta) | acc]
  end

  defp collect({{:., _, [rpc_mod, call]}, meta, _args}, acc, _) when rpc_mod in [:erpc, :rpc] do
    [{:forbidden, ":#{rpc_mod}.#{call}", meta[:line]} | acc]
  end

  # `:erlang.make_fun(:mod, :fun, arity)`: a fun that will be called remotely.
  defp collect({{:., _, [:erlang, :make_fun]}, meta, [mod, fun, _arity]}, acc, _)
       when is_atom(mod) and is_atom(fun) do
    [{:call, {mod, fun}, meta[:line]} | acc]
  end

  # Dynamic dispatch, spawning, signals and messages through `:erlang`. (Local
  # `apply/3` is handled above.)
  defp collect({{:., _, [:erlang, call]}, meta, _}, acc, _) when call in @erlang_forbidden,
    do: [{:forbidden, ":erlang.#{call}", meta[:line]} | acc]

  defp collect({{:., _, [{:__aliases__, _, [:Node]}, spawn]}, meta, _}, acc, _)
       when spawn in [:spawn, :spawn_link, :spawn_monitor] do
    [{:forbidden, "Node.#{spawn}", meta[:line]} | acc]
  end

  # Any other call or capture of a `:beamtalk_*` module.
  defp collect({{:., _, [mod, fun]}, meta, _args}, acc, _) when is_atom(mod) and is_atom(fun) do
    if beamtalk_module?(mod), do: [{:call, {mod, fun}, meta[:line]} | acc], else: acc
  end

  # A call on a module the walker cannot read: a variable (`mod.call(...)`) or a
  # function call (`client().eval(...)`). `var.field` (no parentheses) is a map
  # field, not a call; an alias receiver is a literal module.
  defp collect({{:., _, [receiver, fun]}, meta, args}, acc, _)
       when is_atom(fun) and is_list(args) do
    cond do
      meta[:no_parens] -> acc
      match?({:__aliases__, _, _}, receiver) -> acc
      match?({:__MODULE__, _, _}, receiver) -> acc
      true -> [{:dynamic_receiver, Macro.to_string(receiver), meta[:line]} | acc]
    end
  end

  defp collect(_node, acc, _), do: acc

  # `apply(mod, fun, args)` is the call `mod.fun(args)`: classify it as one. A
  # local module (`__MODULE__`, an alias) is an ordinary local call.
  defp apply_target({:__MODULE__, _, _}, _fun, _meta, acc), do: acc
  defp apply_target({:__aliases__, _, _}, _fun, _meta, acc), do: acc

  defp apply_target(mod, fun, meta, acc) when mod in [:erpc, :rpc],
    do: [
      {:forbidden, ":#{mod}.#{if is_atom(fun), do: fun, else: "?"} via apply", meta[:line]} | acc
    ]

  defp apply_target(mod, fun, meta, acc) when is_atom(mod) and is_atom(fun),
    do: collect({{:., [], [mod, fun]}, meta, []}, acc, "")

  # A variable function on a module that matters is unreadable.
  defp apply_target(mod, fun, meta, acc) when is_atom(mod) do
    if beamtalk_module?(mod) or mod in [:erlang | @gen_modules],
      do: [target(mod, fun, meta) | acc],
      else: acc
  end

  defp apply_target(_mod, _fun, meta, acc), do: [{:dynamic_module, :unknown, meta[:line]} | acc]

  defp target(mod, fun, meta) when is_atom(mod) and is_atom(fun),
    do: {:call, {mod, fun}, meta[:line]}

  defp target(mod, _fun, meta) when is_atom(mod), do: {:call, {mod, :dynamic}, meta[:line]}
  defp target(_mod, _fun, meta), do: {:dynamic_module, :unknown, meta[:line]}

  # `&:mod.fun/n` anywhere inside an `rpc/…` argument.
  defp captures_in(arg) do
    {_, found} =
      Macro.prewalk(arg, [], fn
        {:&, _, [{:/, _, [{{:., _, [mod, fun]}, _, []}, _arity]}]} = node, acc
        when is_atom(mod) and is_atom(fun) ->
          {node, [{mod, fun} | acc]}

        node, acc ->
          {node, acc}
      end)

    found
  end

  defp beamtalk_module?(mod), do: mod |> Atom.to_string() |> String.starts_with?("beamtalk_")
end
