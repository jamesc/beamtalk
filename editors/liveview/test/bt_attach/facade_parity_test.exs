# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.FacadeParityTest do
  @moduledoc """
  Facade parity checks (BT-5201, closed out by BT-5206, epic BT-5200; callers
  and the derived wire-op map, BT-5728).

    * Every key in `BtAttach.Facade`'s `@ops` has an `invoke/3` clause. There is
      no reserved vocabulary: an op is implemented by dispatch or it is not in the
      catalog.
    * Every op is called from `lib/bt_attach_web`: an op nothing dispatches is
      a capability with no use, and is removed rather than kept "just in case".
      Each op a call site names is in the vocabulary.
    * What each op dispatches in the runtime is **derived from the code**: the
      `client()` calls of its `invoke/3` clauses, followed through
      `BtAttach.Workspace` to the op names passed to its one request entry point
      (`request_op/4`, via `dispatch_simple/3` and `dispatch_browse/2`). The
      declared `Facade.wire_ops/1` must equal the derived map, so it cannot
      drift from what `Workspace` sends.
    * Every op name `Workspace` passes to `request_op/4` is a literal in the
      runtime's op table: an unknown or misspelt op fails here, not at runtime.
    * Each facade op's capability class (`:read | :change | :save | :admin`) equals the
      `access` class of each wire operation it sends, read from the runtime's one
      op table (`beamtalk_repl_op_table`) through its pinned JSON snapshot.
  """
  use ExUnit.Case, async: true

  alias BtAttach.Facade

  @facade_source Path.expand("../../lib/bt_attach/facade.ex", __DIR__)
  @workspace_source Path.expand("../../lib/bt_attach/workspace.ex", __DIR__)
  @web_lib Path.expand("../../lib/bt_attach_web", __DIR__)
  # The agent's conversation is no page, and lends objects by itself (BT-7371).
  @agent_lib Path.expand("../../lib/bt_attach/agent", __DIR__)
  @op_table Path.expand(
              "../../../../runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json",
              __DIR__
            )

  # `BtAttach.Workspace`'s request helpers, each taking the op name first.
  # `dispatch_simple/3` and `dispatch_browse/2` pass theirs on to `request_op/4`,
  # the one function that calls `beamtalk_repl_ops:request/3`.
  @request_helpers [:request_op, :dispatch_simple, :dispatch_browse]

  # LiveView functions that take a facade op as an argument and dispatch it, with
  # the op argument's index. A call to one with a literal op is a caller of that
  # op, exactly like `Facade.dispatch/3` with a literal op.
  @forwarders %{
    # `Dock.dispatch_async(socket, pid, op, params, fold, reject, opts)`
    dispatch_async: 2,
    # `GitChanges.git_mutate_event(socket, op, params)`
    git_mutate_event: 1,
    # `NavQuery.run_nav_query(socket, kind)` and friends
    run_nav_query: 1,
    run_nav_query_for: 1,
    run_protocol_nav_query: 1
  }

  # Where `Facade.dispatch/3` may take its op from a variable: inside a
  # forwarder (the op is its argument), and in `Dock.dispatch_job/4`, which runs
  # the op `dispatch_async/7` queued.
  @dynamic_dispatch_defs Map.keys(@forwarders) ++ [:dispatch_job]

  # ── Facade source ────────────────────────────────────────────────────────

  # `%{op => [client function]}`: the `client().fun(...)` calls of each op's
  # `invoke/3` clauses. The catch-all clauses name a variable, not an atom.
  defp invoke_clients do
    @facade_source
    |> quoted()
    |> collect_defs(fn
      {:defp, _, [{:when, _, [{:invoke, _, [op | _]} | _]}, body]} when is_atom(op) -> {op, body}
      {:defp, _, [{:invoke, _, [op | _]}, body]} when is_atom(op) -> {op, body}
      _ -> nil
    end)
    |> Map.new(fn {op, bodies} -> {op, client_calls(bodies)} end)
  end

  defp implemented_ops, do: invoke_clients() |> Map.keys() |> Enum.sort()

  defp client_calls(ast) do
    ast
    |> walk(fn
      {{:., _, [{:client, _, []}, fun]}, _, _} -> [fun]
      _ -> []
    end)
    |> Enum.uniq()
  end

  # ── Workspace source ─────────────────────────────────────────────────────

  # `%{name => body}` for every def/defp of `BtAttach.Workspace` (clauses of one
  # name, any arity, merged).
  defp workspace_defs do
    @workspace_source
    |> quoted()
    |> collect_defs(fn
      {kind, _, [{:when, _, [{name, _, args} | _]}, body]}
      when kind in [:def, :defp] and is_atom(name) and is_list(args) ->
        {name, body}

      {kind, _, [{name, _, args}, body]}
      when kind in [:def, :defp] and is_atom(name) and (is_list(args) or is_nil(args)) ->
        {name, body}

      _ ->
        nil
    end)
  end

  # `[{op_arg, line, enclosing_def}]` for every call to a request helper.
  defp request_call_sites do
    for {name, bodies} <- workspace_defs(),
        {helper, line, [op | _]} <- walk(bodies, &helper_call/1) do
      {helper, op, line, name}
    end
  end

  defp helper_call({helper, meta, args}) when helper in @request_helpers and is_list(args),
    do: [{helper, meta[:line], args}]

  defp helper_call(_), do: []

  # `%{workspace_function => wire ops it sends}`, following local calls.
  defp workspace_wire_ops do
    defs = workspace_defs()

    direct =
      Map.new(defs, fn {name, bodies} ->
        literal = for {_h, _line, [op | _]} <- walk(bodies, &helper_call/1), is_binary(op), do: op
        {name, MapSet.new(literal)}
      end)

    calls =
      Map.new(defs, fn {name, bodies} ->
        called =
          walk(bodies, fn
            {callee, _, args} when is_atom(callee) and is_list(args) -> [callee]
            _ -> []
          end)

        {name, called |> Enum.filter(&Map.has_key?(defs, &1)) |> MapSet.new()}
      end)

    Map.new(defs, fn {name, _} -> {name, closure(name, direct, calls)} end)
  end

  defp closure(name, direct, calls),
    do: closure([name], MapSet.new(), direct, calls, MapSet.new())

  defp closure([], _seen, _direct, _calls, acc), do: acc

  defp closure([name | rest], seen, direct, calls, acc) do
    if MapSet.member?(seen, name) do
      closure(rest, seen, direct, calls, acc)
    else
      next = MapSet.to_list(Map.get(calls, name, MapSet.new()))

      closure(
        next ++ rest,
        MapSet.put(seen, name),
        direct,
        calls,
        MapSet.union(acc, Map.get(direct, name, MapSet.new()))
      )
    end
  end

  # The derived counterpart of `Facade.wire_ops/1`.
  defp derived_wire_ops do
    ws = workspace_wire_ops()

    Map.new(invoke_clients(), fn {op, funs} ->
      wire =
        funs
        |> Enum.flat_map(fn fun ->
          sent = Map.get(ws, fun) || flunk("#{op} calls Workspace.#{fun}, which is not defined")
          MapSet.to_list(sent)
        end)
        |> Enum.uniq()
        |> Enum.sort()

      {op, if(wire == [], do: :local, else: wire)}
    end)
  end

  # ── LiveView callers ─────────────────────────────────────────────────────

  # `[{file, line, enclosing_def, op_arg}]` for every `Facade.dispatch/3` call and
  # every forwarder call in `lib/bt_attach_web`.
  defp dispatch_sites do
    for lib <- [@web_lib, @agent_lib],
        file <- Path.wildcard(Path.join(lib, "**/*.ex")),
        {name, bodies} <- file |> File.read!() |> Code.string_to_quoted!(file: file) |> all_defs(),
        {line, op} <- walk(bodies, &dispatch_op/1) do
      {Path.relative_to(file, lib), line, name, op}
    end
  end

  defp dispatch_op({{:., _, [{:__aliases__, _, alias}, :dispatch]}, meta, [op | _]})
       when alias in [[:Facade], [:BtAttach, :Facade]],
       do: [{meta[:line], op}]

  defp dispatch_op({{:., _, [_mod, fun]}, meta, args}) when is_map_key(@forwarders, fun),
    do: forwarded_op(fun, meta, args)

  defp dispatch_op({fun, meta, args}) when is_map_key(@forwarders, fun) and is_list(args),
    do: forwarded_op(fun, meta, args)

  defp dispatch_op(_), do: []

  defp forwarded_op(fun, meta, args) do
    case Enum.at(args, @forwarders[fun]) do
      nil -> []
      op -> [{meta[:line], op}]
    end
  end

  defp called_ops, do: for({_f, _l, _d, op} <- dispatch_sites(), is_atom(op), uniq: true, do: op)

  # ── Op table ─────────────────────────────────────────────────────────────

  # `%{"eval" => :change, ...}`: the runtime's access class of each operation.
  defp table_access do
    @op_table
    |> File.read!()
    |> :json.decode()
    |> Map.new(fn %{"op" => op, "access" => access} -> {op, String.to_existing_atom(access)} end)
  end

  # ── Tests ────────────────────────────────────────────────────────────────

  test "every op in @ops has an invoke/3 clause (no reserved vocabulary)" do
    assert Facade.ops() -- implemented_ops() == [],
           """
           Facade ops without an invoke/3 clause: #{inspect(Facade.ops() -- implemented_ops())}
           Implement the op through dispatch, or remove it from @ops. There is no reserved
           list (BT-5206).
           """
  end

  test "the facade has no reserved-op list any more" do
    refute function_exported?(Facade, :reserved_ops, 0)
  end

  test "an invoke/3 clause exists only for ops in the vocabulary" do
    # `dispatch/3` rejects off-vocabulary ops before `invoke/3`, so a clause for
    # one is dead code that looks like a capability.
    assert implemented_ops() -- Facade.ops() == []
  end

  describe "callers in lib/bt_attach_web and lib/bt_attach/agent (BT-5728)" do
    test "every op has at least one caller" do
      uncalled = Enum.sort(Facade.ops() -- called_ops())

      assert uncalled == [],
             """
             Facade ops that no page and no conversation dispatches: #{inspect(uncalled)}
             Remove the op (and the Workspace function only it used), or add the caller.
             """
    end

    test "every op a call site names is in the vocabulary" do
      unknown = called_ops() -- Facade.ops()
      assert unknown == [], "dispatches of ops outside @ops: #{inspect(unknown)}"
    end

    test "an op is a variable only inside a forwarder" do
      dynamic =
        for {file, line, def_name, op} <- dispatch_sites(),
            not is_atom(op),
            def_name not in @dynamic_dispatch_defs,
            do: "#{file}:#{line} (in #{def_name})"

      assert dynamic == [],
             """
             A facade op taken from a variable hides its caller from this test:
               #{Enum.join(dynamic, "\n  ")}
             Dispatch a literal op, or list the function in @forwarders with its op argument.
             """
    end

    test "every forwarder is still defined" do
      defined =
        for file <- Path.wildcard(Path.join(@web_lib, "**/*.ex")),
            {name, _} <- file |> File.read!() |> Code.string_to_quoted!() |> all_defs(),
            into: MapSet.new(),
            do: name

      for name <- @dynamic_dispatch_defs do
        assert MapSet.member?(defined, name), "#{name} is listed but not defined: delete it"
      end
    end

    test "the caller walk sees literal, forwarded and variable ops" do
      src = """
      defmodule Fake do
        def a(s), do: Facade.dispatch(:actors, %{}, s)
        def b(s), do: BtAttach.Facade.dispatch(:kill, %{}, s)
        def c(s), do: Dock.dispatch_async(s, self(), :flush, %{}, & &1, & &1)
        def d(s, op), do: Facade.dispatch(op, %{}, s)
      end
      """

      sites =
        for {name, bodies} <- src |> Code.string_to_quoted!() |> all_defs(),
            {_line, op} <- walk(bodies, &dispatch_op/1),
            do: {name, op}

      assert {:a, :actors} in sites
      assert {:b, :kill} in sites
      assert {:c, :flush} in sites
      assert Enum.any?(sites, &match?({:d, {:op, _, _}}, &1))
    end
  end

  describe "what each op sends, derived from the code (BT-5728)" do
    test "Facade.wire_ops/1 is the map derived from invoke/3 and Workspace" do
      derived = derived_wire_ops()

      mismatched =
        for op <- Facade.ops(),
            declared = Facade.wire_ops(op),
            sorted = if(is_list(declared), do: Enum.sort(declared), else: declared),
            sorted != derived[op],
            do: {op, declared: declared, derived: derived[op]}

      assert mismatched == [],
             """
             @wire_ops disagrees with what the code sends: #{inspect(mismatched, pretty: true)}
             Update @wire_ops to the derived value.
             """
    end

    test "Workspace passes request_op/4 only literal op names, each in the op table" do
      table = table_access()

      problems =
        for {helper, op, line, def_name} <- request_call_sites(),
            problem = request_site_problem(helper, op, def_name, table),
            do: "workspace.ex:#{line} #{helper}(#{Macro.to_string(op)}): #{problem}"

      assert problems == [], Enum.join(problems, "\n")
    end

    test "the derivation is not vacuous" do
      derived = derived_wire_ops()
      assert derived[:eval] == ["eval"]
      assert derived[:run_tests] == ["test", "test-all"]
      assert derived[:inspect] == ["children", "inspect", "process-info"]
      assert derived[:subscribe_classes] == :local
      assert length(request_call_sites()) > 40
    end
  end

  # nil when the call site is fine, else what is wrong with it.
  defp request_site_problem(_helper, op, _def_name, table) when is_binary(op) do
    unless Map.has_key?(table, op), do: "not an op in the runtime op table"
  end

  # The helpers pass their own `op` parameter on to `request_op/4`.
  defp request_site_problem(_helper, {:op, _, ctx}, def_name, _table)
       when is_atom(ctx) and def_name in [:dispatch_simple, :dispatch_browse],
       do: nil

  defp request_site_problem(_helper, _op, _def_name, _table),
    do: "the op name is not a literal String, so it cannot be checked"

  describe "capability classes against the runtime op table" do
    test "every op says what it dispatches" do
      missing = Enum.reject(Facade.ops(), &Facade.wire_ops/1)

      assert missing == [],
             "ops with no @wire_ops entry (add the wire op or :local): #{inspect(missing)}"

      for op <- Facade.ops() do
        assert match?([_ | _], Facade.wire_ops(op)) or Facade.wire_ops(op) == :local,
               "#{op}: @wire_ops must be a non-empty list or :local"
      end
    end

    test "each op's class equals the access class of every wire operation it sends" do
      table = table_access()

      for op <- Facade.ops(), [_ | _] = wire <- [Facade.wire_ops(op)] do
        for wire_op <- wire do
          assert Map.has_key?(table, wire_op),
                 "#{op} sends `#{wire_op}`, which is not in the runtime op table"

          assert Facade.capability(op) == table[wire_op],
                 "#{op} is #{inspect(Facade.capability(op))} but `#{wire_op}` is " <>
                   "#{inspect(table[wire_op])} in the runtime op table"
        end
      end
    end

    test "the only ops that skip the check are subscriptions, session bindings, lending, crashes and kept runs" do
      unchecked =
        for op <- Facade.ops(), not is_list(Facade.wire_ops(op)), do: op

      # `subscribe_*` and `unsubscribe_*` ride the subscription facade, not an op.
      subscriptions = for op <- unchecked, String.contains?(to_string(op), "subscribe"), do: op

      assert Enum.sort(unchecked -- subscriptions) ==
               [:bindings, :crashes, :forget_runs, :keep_run, :kept_runs, :lend, :name_term],
             "a new op skips the table check; give it a wire operation if it has one"
    end

    # BT-5728: these used to evaluate Beamtalk source the editor built from the
    # names (remove / rename), through `eval` — a `change` op. Each is now a
    # wire op of its own, checked against the table.
    test "only eval dispatches eval: refactors have wire ops of their own" do
      assert for(op <- Facade.ops(), Facade.wire_ops(op) == ["eval"], do: op) == [:eval]

      assert Facade.wire_ops(:remove_method) == ["remove-method"]
      assert Facade.wire_ops(:remove_class) == ["remove-class"]
      assert Facade.wire_ops(:rename_class) == ["rename-class"]
      assert Facade.wire_ops(:rename_method) == ["rename-method"]
    end

    test "the refactors and the test-run Stop are change" do
      for op <- ~w(remove_method remove_class rename_class rename_method cancel_tests)a do
        assert Facade.capability(op) == :change
      end
    end

    test "every runtime operation has an access class" do
      for {op, access} <- table_access() do
        assert access in [:read, :change, :save, :admin], "#{op} has no valid access class"
      end
    end

    test "the guard guards itself: a mismatch is reported" do
      # A class the table disagrees with would fail the per-op check above; prove
      # the comparison is not vacuous by checking a known-different pair.
      table = table_access()
      assert table["eval"] == :change
      assert table["browse-classes"] == :read
      assert table["flush"] == :save
      assert table["kill"] == :admin
      refute Facade.capability(:browse_classes) == table["eval"]
    end
  end

  # ── AST helpers ──────────────────────────────────────────────────────────

  defp quoted(path), do: path |> File.read!() |> Code.string_to_quoted!(file: path)

  # `%{key => [body]}` for every top-level def/defp the matcher accepts.
  defp collect_defs(ast, matcher) do
    {_ast, acc} =
      Macro.prewalk(ast, %{}, fn node, acc ->
        case matcher.(node) do
          {key, body} -> {node, Map.update(acc, key, [body], &[body | &1])}
          nil -> {node, acc}
        end
      end)

    acc
  end

  # `%{def_name => [body]}` for every def/defp/defmacro in `ast`.
  defp all_defs(ast) do
    collect_defs(ast, fn
      {kind, _, [{:when, _, [{name, _, _} | _]}, body]} when kind in [:def, :defp] -> {name, body}
      {kind, _, [{name, _, _}, body]} when kind in [:def, :defp] and is_atom(name) -> {name, body}
      _ -> nil
    end)
  end

  # Every value `fun` returns for a node of `ast`, concatenated.
  defp walk(ast, fun) do
    {_ast, acc} = Macro.prewalk(ast, [], fn node, acc -> {node, fun.(node) ++ acc} end)
    Enum.reverse(acc)
  end
end
