# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.WorkspaceTest do
  @moduledoc """
  Unit tests for the pure, non-RPC parts of the Attach client. These run in the
  default `mix test` (no `:workspace` tag) because they need no live workspace.

  `format_value/1` must stay surface-consistent with the canonical Rust
  formatter `beamtalk_repl_protocol::format::format_value` (Plain mode), which
  the CLI / MCP / browser share — these assertions mirror its snapshot tests so
  drift is caught here.
  """
  use ExUnit.Case, async: true

  # Shared with the desktop broker (crates/beamtalk-desktop-broker/src/sname.rs).
  @sname_fixture_path Path.expand(
                        "../../../../tests/conformance/attach_sname_conformance.json",
                        __DIR__
                      )
  @external_resource @sname_fixture_path
  @sname_fixture @sname_fixture_path |> File.read!() |> :json.decode()

  # Shared with Rust `beamtalk_workspace::loopback_dist_for` (BT-5185).
  @loopback_fixture_path Path.expand(
                           "../../../../tests/conformance/loopback_dist_conformance.json",
                           __DIR__
                         )
  @external_resource @loopback_fixture_path
  @loopback_fixture @loopback_fixture_path |> File.read!() |> :json.decode()

  alias BtAttach.Workspace

  describe "format_value/1 — surface-consistent with the Rust formatter (Plain mode)" do
    test "plain string renders verbatim" do
      assert Workspace.format_value("hello") == "hello"
    end

    test "actor pid string renders verbatim" do
      assert Workspace.format_value("#Actor<0.123.0>") == "#Actor<0.123.0>"
    end

    test "block string renders verbatim" do
      assert Workspace.format_value("a Block/2") == "a Block/2"
    end

    test "float arrives as a string (BT-1336) and renders verbatim" do
      assert Workspace.format_value("6.0") == "6.0"
    end

    test "raw float value renders via Float.to_string/1" do
      # The is_float/1 guard handles a term that arrives as a native float
      # (rather than the BT-1336 string form), e.g. from a fallback inspect path.
      assert Workspace.format_value(6.0) == "6.0"
      assert Workspace.format_value(3.14159) == "3.14159"
    end

    test "integer renders as its digits" do
      assert Workspace.format_value(42) == "42"
    end

    test "booleans render as true/false" do
      assert Workspace.format_value(true) == "true"
      assert Workspace.format_value(false) == "false"
    end

    test "null renders as nil" do
      assert Workspace.format_value(nil) == "nil"
    end

    test "list renders as a Beamtalk list literal" do
      assert Workspace.format_value([1, 2, 3]) == "#(1, 2, 3)"
    end

    test "empty list renders as #()" do
      assert Workspace.format_value([]) == "#()"
    end

    test "nested list renders recursively" do
      assert Workspace.format_value([[1, 2], [3, 4]]) == "#(#(1, 2), #(3, 4))"
    end

    test "map renders as {k: v, ...}" do
      # Single key keeps the assertion order-independent (maps are unordered).
      assert Workspace.format_value(%{"x" => 1}) == "{x: 1}"
    end

    test "map values are recursively formatted" do
      assert Workspace.format_value(%{"items" => [1, 2]}) == "{items: #(1, 2)}"
    end

    test "a shape none of the typed clauses match falls back to inspect/1" do
      # Every JSON-safe shape (binary/integer/bool/nil/float/list/map) has its
      # own clause above; a bare atom or tuple can't arrive from a real
      # term_to_json/1 encode, but the catch-all exists so a future/odd shape
      # degrades to inspect/1 rather than raising a FunctionClauseError.
      assert Workspace.format_value(:an_atom) == inspect(:an_atom)
      assert Workspace.format_value({:a, :tuple}) == inspect({:a, :tuple})
    end
  end

  describe "format_flush_summary/1 — write-surface flush rendering (BT-2409, ADR 0082)" do
    test "a clean flush reports the written count and file count" do
      # The workspace returns a FlushResult-shaped atom-keyed map over distribution.
      summary = %{
        :"$beamtalk_class" => :FlushResult,
        flushed: 2,
        files: ["src/counter.bt", "src/greeter.bt"],
        newClasses: 0,
        skipped: [],
        conflicts: []
      }

      assert Workspace.format_flush_summary(summary) ==
               "Flushed 2 change(s) across 2 file(s)"
    end

    test "nothing-to-flush renders zero counts without conflict/skip suffixes" do
      summary = %{flushed: 0, files: [], skipped: [], conflicts: []}
      assert Workspace.format_flush_summary(summary) == "Flushed 0 change(s) across 0 file(s)"
    end

    test "conflicts and skipped entries are surfaced as recoverable suffixes" do
      summary = %{
        flushed: 1,
        files: ["src/counter.bt"],
        skipped: [%{seq: 7, reason: "stdlib"}],
        conflicts: [%{file: "src/other.bt", reason: "external_edit", seqs: [9]}]
      }

      result = Workspace.format_flush_summary(summary)
      assert result =~ "Flushed 1 change(s) across 1 file(s)"
      assert result =~ "1 conflict(s)"
      assert result =~ "1 skipped"
    end

    test "string-keyed summary (e.g. JSON-decoded) reads the same fields" do
      summary = %{"flushed" => 1, "files" => ["a.bt"], "skipped" => [], "conflicts" => []}
      assert Workspace.format_flush_summary(summary) == "Flushed 1 change(s) across 1 file(s)"
    end

    test "a summary's warnings are listed after the counts (BT-5776)" do
      summary = %{
        "flushed" => 1,
        "files" => ["a.bt"],
        "skipped" => [],
        "conflicts" => [],
        "warnings" => ["Loaded, but Shape kept the old provisions of Greeting."]
      }

      assert Workspace.format_flush_summary(summary) ==
               "Flushed 1 change(s) across 1 file(s) · Warning: Loaded, but Shape kept the old provisions of Greeting."
    end

    test "an unexpected non-map shape degrades to inspect/1 rather than crashing" do
      assert Workspace.format_flush_summary({:error, :boom}) == "{:error, :boom}"
    end
  end

  describe "pending_rows/1 — collapse the Changes pane to one row per method (BT-2574)" do
    # A change-entry value map as it arrives over distribution from
    # `beamtalk_workspace_changelog_views:change_entries/0` (atom keys; className /
    # selector / kind as atoms; derived `active` + `shadowed` booleans).
    defp entry(seq, selector, opts) do
      %{
        seq: seq,
        className: :Counter,
        selector: selector,
        kind: :instance,
        intent: :durable,
        flushable: true,
        flushed: false,
        authorKind: :human,
        active: Keyword.get(opts, :active, true),
        shadowed: Keyword.get(opts, :shadowed, false),
        clean: Keyword.get(opts, :clean, false),
        diff: Keyword.get(opts, :diff, nil),
        side: Keyword.get(opts, :side, :instance)
      }
    end

    test "a class rename that keeps the name is a move" do
      rename = fn old -> Map.merge(entry(0, nil, []), %{kind: "rename-class", oldClass: old}) end

      assert [%{moved: true}] = Workspace.pending_rows([rename.("Counter")])
      assert [%{moved: false}] = Workspace.pending_rows([rename.("Tally")])
      assert [%{moved: false}] = Workspace.pending_rows([rename.(nil)])
      assert [%{moved: false}] = Workspace.pending_rows([entry(0, :increment, [])])
    end

    test "drops shadowed entries, keeps active survivors, newest-first" do
      # Counter>>increment patched then reverted (the older entry is shadowed),
      # plus an unrelated Counter>>decrement patch.
      entries = [
        entry(0, :increment, shadowed: true),
        entry(1, :increment, shadowed: false),
        entry(2, :decrement, shadowed: false)
      ]

      rows = Workspace.pending_rows(entries)

      assert length(rows) == 2
      # change_entries/0 is oldest-first; pending_rows renders newest-first.
      assert Enum.map(rows, & &1.selector) == ["decrement", "increment"]
    end

    test "only the newest change of a method can be undone" do
      undo = fn entries ->
        for row <- Workspace.pending_rows(entries),
            do: {row.kind, row.side, Workspace.revert_selector(row)}
      end

      renamed = %{entry(0, :bar, side: :instance) | kind: :"rename-method"}

      assert undo.([renamed, entry(1, :bar, side: :instance)]) ==
               [{"instance", "instance", "bar"}, {"rename-method", "instance", nil}]

      # The edit is undone: the workspace reports it as clean.
      assert undo.([renamed, entry(1, :bar, clean: true)]) ==
               [{"rename-method", "instance", "bar"}]

      # The other side of the class, another method and another class are not in the way.
      others = [
        %{entry(1, :bar, side: :class) | kind: :class},
        entry(2, :baz, []),
        %{entry(3, :bar, []) | className: :Other}
      ]

      assert {"rename-method", "instance", "bar"} in undo.([renamed | others])

      # Changes of a whole class are told apart by their kind.
      whole =
        for {kind, seq} <- [{:"remove-class", 0}, {:"new-class", 1}],
            do: %{entry(seq, nil, side: nil) | kind: kind}

      assert undo.(whole) == [
               {"new-class", nil, "new-class"},
               {"remove-class", nil, "remove-class"}
             ]
    end

    test "drops inactive entries entirely" do
      assert Workspace.pending_rows([entry(0, :render, active: false)]) == []
    end

    test "a row knows every unsaved entry agents made in its class" do
      agent = &Map.put(entry(&1, &2, &3), :authorKind, "agent")

      rows =
        Workspace.pending_rows([
          agent.(0, :increment, active: false),
          agent.(1, :increment, shadowed: true),
          agent.(2, :reset, clean: true),
          entry(3, :increment, [])
        ])

      assert [%{selector: "increment", agent_seqs: [1, 2]}] = rows
    end

    test "a try that says what the file says is undone with the agent's edit it hides" do
      hidden =
        1
        |> entry(:increment, shadowed: true)
        |> Map.merge(%{authorKind: "agent", hiddenByTries: [2, 3]})

      earlier = entry(2, :increment, shadowed: true)

      seqs =
        &(Workspace.pending_rows([hidden, earlier, &1]) |> Enum.map(fn r -> r.agent_seqs end))

      assert seqs.(entry(3, :increment, clean: true)) == [[1, 2, 3]]
      # One that says something else is somebody's work, and has a row of its own.
      assert seqs.(entry(3, :increment, [])) == [[1], [1]]
    end

    test "every row knows whether autoflush waits" do
      edit = entry(0, :increment, [])
      other = entry(1, :reset, [])
      holds = &Enum.map(Workspace.pending_rows(&1), fn row -> row.holds_autoflush end)

      assert holds.([edit, other]) == [false, false]
      assert holds.([Map.put(edit, :holdsAutoflush, true), other]) == [true, true]
    end

    test "an edit that a save writes has a row also when a later try hides it" do
      hidden = Map.put(entry(1, :increment, shadowed: true), :hiddenByTries, [4])
      before = entry(0, :increment, shadowed: true)
      others = [entry(2, :reset, clean: true), entry(3, :increment, side: :class, clean: true)]
      clean = entry(4, :increment, clean: true)

      assert [%{selector: "increment", hidden_with: [1, 4]} = row] =
               Workspace.pending_rows([before, hidden] ++ others ++ [clean])

      assert Workspace.revert_selector(row) == "increment"

      # A try that is not what the file says has a row too, and is undone first.
      assert [%{hidden_with: nil, buried: false}, %{hidden_with: [1, 4], buried: true}] =
               Workspace.pending_rows([before, hidden, entry(4, :increment, [])])
    end

    test "a missing shadowed key (older workspace build) is treated as not shadowed" do
      raw = %{
        seq: 0,
        className: :Counter,
        selector: :increment,
        kind: :instance,
        intent: :durable,
        flushable: true,
        flushed: false,
        authorKind: :human,
        active: true
      }

      assert [%{selector: "increment"}] = Workspace.pending_rows([raw])
    end

    test "drops clean entries (reverted back to disk — disappear when clean)" do
      assert Workspace.pending_rows([entry(0, :increment, clean: true)]) == []
    end

    test "carries the net-vs-disk diff onto the row" do
      [row] = Workspace.pending_rows([entry(0, :increment, diff: "- a\n+ b\n")])
      assert row.diff == "- a\n+ b\n"
    end

    test "a row with no computed diff carries nil" do
      [row] = Workspace.pending_rows([entry(0, :increment, [])])
      assert row.diff == nil
    end

    test "carries the entry's side onto the row (ADR 0112, BT-3187)" do
      [instance_row] = Workspace.pending_rows([entry(0, :foo, side: :instance)])
      assert instance_row.side == "instance"

      [class_row] = Workspace.pending_rows([entry(0, :foo, side: :class)])
      assert class_row.side == "class"
    end

    test "a sideless (new-class) entry's side is nil, not the string \"nil\"" do
      [row] = Workspace.pending_rows([entry(0, :foo, side: nil)])
      assert row.side == nil
    end

    test "a missing side key (older workspace build) defaults to nil" do
      raw = %{
        seq: 0,
        className: :Counter,
        selector: :increment,
        kind: :instance,
        intent: :durable,
        flushable: true,
        flushed: false,
        authorKind: :human,
        active: true
      }

      assert [%{side: nil}] = Workspace.pending_rows([raw])
    end

    test "a new-class entry (nil selector) renders a class placeholder" do
      # A brand-new class definition has no selector of its own — ChangeLog
      # sends `selector: nil` for that entry, and the row shows "(class)"
      # rather than the empty string `to_string(nil)` would otherwise produce.
      [row] = Workspace.pending_rows([entry(0, nil, [])])
      assert row.selector == "(class)"
    end
  end

  describe "browse-surface wrappers (System Browser data source, ADR 0095 / BT-2488)" do
    # No live workspace here, so the RPC targets an unconnected node. The
    # contract under test: the wrappers route through `dispatch_browse/2` and
    # surface a `{:badrpc, :nodedown}` as `{:error, {:unreachable, _}}` rather
    # than crashing — the same graceful-degradation other Attach reads use.
    test "browse_classes against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_classes()
    end

    test "browse_protocols against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_protocols("Counter", "instance")
    end

    test "browse_method_source against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} =
               Workspace.browse_method_source("Counter", "instance", "increment")
    end

    test "browse_class_definition against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_class_definition("Counter")
    end

    test "the browse wrappers reject non-binary arguments (guard contract)" do
      # apply/3 keeps the deliberately mistyped arguments opaque to the
      # compiler's type checker, which would otherwise warn on these calls.
      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :browse_protocols, [:Counter, "instance"])
      end

      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :browse_class_definition, [:Counter])
      end

      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :browse_method_source, ["Counter", :instance, "increment"])
      end
    end

    # BT-3238/BT-2578/BT-2648/BT-2903: the remaining browse-surface wrappers all
    # route through the same `dispatch_browse/2` plumbing exercised above, so
    # against an unreachable workspace a single call each is enough to prove the
    # wrapper builds its request and reaches the shared dispatcher (the branch
    # matrix itself is covered by the meck-based `workspace_rpc_test.exs`).
    test "browse_categories against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_categories("Counter")
    end

    test "browse_native_source/1,2 against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_native_source("Counter")
      assert {:error, {:unreachable, _}} = Workspace.browse_native_source("Counter", "increment")
    end

    test "browse_native_module_source against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_native_module_source("lists")
    end

    test "browse_native_modules against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_native_modules()
    end

    test "browse_type_aliases against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_type_aliases()
    end

    test "browse_alias_source/1,2 against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.browse_alias_source("RestartStrategy")

      assert {:error, {:unreachable, _}} =
               Workspace.browse_alias_source("RestartStrategy", "my_app")
    end

    test "save_native_source against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} =
               Workspace.save_native_source("mymod", "-module(mymod).")
    end

    test "save_section against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.save_section("Counter", "Accessing")

      assert {:error, {:unreachable, _}} =
               Workspace.save_section("Counter", "Accessing", old_name: "Old")

      assert {:error, {:unreachable, _}} =
               Workspace.save_section("Counter", "Accessing", before_selector: "increment")
    end
  end

  describe "git-surface wrappers (cockpit VCS surface, ADR 0082 / BT-2586)" do
    # No live workspace here, so the RPC targets an unconnected node. The
    # contract: every git wrapper surfaces a `{:badrpc, :nodedown}` as
    # `{:error, {:unreachable, _}}` rather than crashing — the graceful
    # degradation the panel relies on when the project is unreachable.
    test "git_status against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.git_status()
    end

    test "git_diff against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.git_diff("src/foo.bt")
    end

    test "git_log against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.git_log(10)
    end

    test "the mutating git wrappers degrade to an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.git_stage("a.bt")
      assert {:error, {:unreachable, _}} = Workspace.git_unstage("a.bt")
      assert {:error, {:unreachable, _}} = Workspace.git_commit("wip")
      assert {:error, {:unreachable, _}} = Workspace.git_revert_file("a.bt")
    end

    test "the git wrappers reject non-binary / non-positive arguments (guard contract)" do
      assert_raise FunctionClauseError, fn -> apply(Workspace, :git_diff, [:src]) end
      assert_raise FunctionClauseError, fn -> apply(Workspace, :git_log, [0]) end
      assert_raise FunctionClauseError, fn -> apply(Workspace, :git_commit, [:wip]) end
      assert_raise FunctionClauseError, fn -> apply(Workspace, :git_stage, [42]) end
    end

    # BT-7339: an unreachable workspace is not one with autoflush off. The old
    # screens take an error as off (BT-2590, `workspace_mount_load_test.exs`).
    test "autoflush against an unreachable workspace is an error" do
      assert {:error, {:unreachable, _reason}} = Workspace.autoflush()
    end
  end

  describe "navigation-surface wrappers (Senders/Implementors + omni search, BT-2495)" do
    # No live workspace: the RPC targets an unconnected node, so the wrappers must
    # surface `{:badrpc, :nodedown}` as `{:error, {:unreachable, _}}` through
    # `dispatch_browse/2` (the same graceful degradation the browse wrappers use),
    # not crash.
    test "senders_of against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.senders_of("increment")
    end

    test "implementors_of against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.implementors_of("increment")
    end

    test "symbol_index against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.symbol_index()
      assert {:error, {:unreachable, _}} = Workspace.symbol_index("user")
    end

    test "the navigation wrappers reject non-binary arguments (guard contract)" do
      # Dispatch via apply/3 so the runtime guard is exercised without Elixir's
      # compile-time type checker statically flagging the deliberately-bad literal
      # against the binary() guard (a --warnings-as-errors failure on a full build).
      assert_raise FunctionClauseError, fn -> apply(Workspace, :senders_of, [:increment]) end
      assert_raise FunctionClauseError, fn -> apply(Workspace, :implementors_of, [42]) end
      assert_raise FunctionClauseError, fn -> apply(Workspace, :symbol_index, [:all]) end
    end
  end

  describe "protocol-action wrappers (Required methods / Conforming classes, BT-2639)" do
    # No live workspace: the protocol-action wrappers go through the same
    # `dispatch_browse/2` path, so an unreachable node degrades to
    # `{:error, {:unreachable, _}}` rather than crashing.
    test "required_methods_of against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.required_methods_of("Printable")
    end

    test "conforming_classes_of against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.conforming_classes_of("Printable")
      assert {:error, {:unreachable, _}} = Workspace.type_users_of("StageMode")
    end

    test "the protocol-action wrappers reject non-binary arguments (guard contract)" do
      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :required_methods_of, [:Printable])
      end

      assert_raise FunctionClauseError, fn -> apply(Workspace, :conforming_classes_of, [42]) end
    end
  end

  describe "native-module callers wrapper (reverse FFI nav, BT-2669)" do
    # No live workspace: the wrapper goes through the same `dispatch_browse/2`
    # path, so an unreachable node degrades to `{:error, {:unreachable, _}}`
    # rather than crashing.
    test "callers_of_native_module against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.callers_of_native_module("lists")
    end

    test "the callers wrapper rejects non-binary arguments (guard contract)" do
      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :callers_of_native_module, [:lists])
      end
    end
  end

  describe "save/flush write-surface wrappers (New File + revert, ADR 0082 Phase 5, BT-2293)" do
    # No live workspace: the RPC targets an unconnected node, so the wrappers must
    # surface `{:badrpc, :nodedown}` as `{:error, {:unreachable, _}}` (the same
    # graceful degradation the read wrappers use), not crash.
    test "new_class against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} =
               Workspace.new_class("Object subclass: Greeter", "src/greeter.bt", "liveview")
    end

    test "revert against an unreachable workspace returns an unreachable error" do
      assert {:error, {:unreachable, _}} = Workspace.revert("Counter", "increment")
    end

    test "revert/3 with an explicit side against an unreachable workspace returns an unreachable error (ADR 0112, BT-3187)" do
      assert {:error, {:unreachable, _}} = Workspace.revert("Counter", "foo", "instance")
      assert {:error, {:unreachable, _}} = Workspace.revert("Counter", "foo", "class")
    end

    test "the write wrappers reject non-binary arguments (guard contract)" do
      # apply/3 keeps the deliberately mistyped arguments opaque to the compiler's
      # type checker, which would otherwise warn against the binary() guards.
      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :new_class, ["Object subclass: G", :path, "liveview"])
      end

      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :new_class, [42, "src/g.bt", "liveview"])
      end

      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :revert, ["Counter", :increment])
      end

      assert_raise FunctionClauseError, fn ->
        apply(Workspace, :revert, [:Counter, "increment"])
      end
    end
  end

  describe "subscription facade wrappers (BT-2399/BT-2598/BT-2779/BT-2489)" do
    # No live workspace: every subscribe/unsubscribe wrapper is a thin
    # `rpc(:beamtalk_repl_subscriptions, ..., [...])` pass-through with no case
    # wrapping, so against an unreachable node it returns `{:badrpc, :nodedown}`
    # verbatim rather than crashing.
    test "transcript/bindings/classes/reload_check subscribe+unsubscribe hit an unreachable workspace" do
      pid = self()

      assert {:badrpc, _} = Workspace.subscribe_transcript(pid)
      assert {:badrpc, _} = Workspace.unsubscribe_transcript(pid)
      assert {:badrpc, _} = Workspace.subscribe_bindings(pid)
      assert {:badrpc, _} = Workspace.unsubscribe_bindings(pid)
      assert {:badrpc, _} = Workspace.subscribe_classes(pid)
      assert {:badrpc, _} = Workspace.unsubscribe_classes(pid)
      assert {:badrpc, _} = Workspace.subscribe_reload_check(pid)
      assert {:badrpc, _} = Workspace.unsubscribe_reload_check(pid)
    end

    test "subscribe_object_changes/2 against an unreachable workspace for a pid-backed object" do
      pid = self()

      assert {:badrpc, _} =
               Workspace.subscribe_object_changes(
                 {:beamtalk_object, "Counter", Counter, pid},
                 pid
               )

      assert {:badrpc, _} =
               Workspace.unsubscribe_object_changes(
                 {:beamtalk_object, "Counter", Counter, pid},
                 pid
               )
    end

    test "subscribe_object_changes/2 rejects a non-inspectable term" do
      pid = self()
      assert Workspace.subscribe_object_changes("not a handle", pid) == {:error, :not_inspectable}

      assert Workspace.unsubscribe_object_changes("not a handle", pid) ==
               {:error, :not_inspectable}
    end
  end

  describe "list_bindings/1 against an unreachable workspace" do
    test "returns an unreachable error rather than crashing" do
      assert {:error, {:unreachable, _}} = Workspace.list_bindings(self())
    end
  end

  describe "attach_sname/2 — self node-name seeding (ADR 0097 Implementation §1a)" do
    test "with no suffix, falls back to a unique-integer name (today's behaviour)" do
      name = Workspace.attach_sname(nil, "999")
      assert Atom.to_string(name) =~ ~r/^bt_attach_\d+@localhost$/
    end

    test "an empty-string suffix is treated the same as unset" do
      name = Workspace.attach_sname("", "999")
      assert Atom.to_string(name) =~ ~r/^bt_attach_\d+@localhost$/
    end

    test "two unset-suffix calls never collide (System.unique_integer/1)" do
      refute Workspace.attach_sname(nil, "1") == Workspace.attach_sname(nil, "1")
    end

    test "a workspace-id suffix is combined with the given OS-pid entropy" do
      assert Workspace.attach_sname("ws-42", "1234") == :"bt_attach_ws-42_1234@localhost"
    end

    # Shared with the desktop broker's `predict_node_name` (sname.rs): both read
    # tests/conformance/attach_sname_conformance.json.
    for %{"name" => name, "suffix" => suffix, "os_pid" => os_pid, "node_name" => node_name} <-
          @sname_fixture["with_suffix"] do
      test "conformance: #{name}" do
        assert Workspace.attach_sname(unquote(suffix), unquote(Integer.to_string(os_pid))) ==
                 String.to_atom(unquote(node_name))
      end
    end

    for suffix <- @sname_fixture["without_suffix"]["suffixes"] do
      test "conformance: unset suffix #{inspect(suffix)} matches the fixture pattern" do
        suffix = unquote(if suffix == :null, do: nil, else: suffix)
        pattern = Regex.compile!(unquote(@sname_fixture["without_suffix"]["node_name_pattern"]))

        assert Atom.to_string(Workspace.attach_sname(suffix, "999")) =~ pattern
      end
    end

    test "the same suffix with different os_pid values never collides (per-process entropy)" do
      # This is the exact bug ADR 0097 calls out: an id-only seed would collide
      # deterministically when two fronts attach to the same workspace.
      refute Workspace.attach_sname("ws-42", "1") == Workspace.attach_sname("ws-42", "2")
    end

    test "attach_sname/0 evaluates its real default args (BT_ATTACH_NODE_SUFFIX + this VM's os pid)" do
      # Every test above passes both args explicitly, which never exercises the
      # default-value expressions themselves (`System.get_env/1`, `System.pid/0`).
      # This suite's env has no BT_ATTACH_NODE_SUFFIX set, so the 0-arity call
      # takes the same unset-suffix branch as `attach_sname(nil, _)`.
      refute System.get_env("BT_ATTACH_NODE_SUFFIX")
      name = Workspace.attach_sname()
      assert Atom.to_string(name) =~ ~r/^bt_attach_\d+@localhost$/
    end

    test "attach_sname/1 evaluates only the os_pid default (an explicit suffix, no os_pid arg)" do
      # Elixir's compiler generates a distinct default-filling clause per
      # arity, so the 0-arity call above and this 1-arity call independently
      # exercise the `suffix` and `os_pid` default-value expressions.
      name = Workspace.attach_sname("ws-42")
      assert Atom.to_string(name) =~ ~r/^bt_attach_ws-42_\d+@localhost$/
    end
  end

  describe "epmd_reachable?/2 — local epmd probe (ADR 0097 Implementation §1c)" do
    test "true when something is listening on the given host/port" do
      {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, ip: {127, 0, 0, 1}])
      {:ok, port} = :inet.port(listener)

      on_exit(fn -> :gen_tcp.close(listener) end)

      assert Workspace.epmd_reachable?(~c"127.0.0.1", port) == true
    end

    test "false when nothing is listening on the given host/port" do
      # Bind port 0 to get a free port, then close it immediately so the OS
      # frees it back up but nothing is listening there for our probe.
      {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, ip: {127, 0, 0, 1}])
      {:ok, port} = :inet.port(listener)
      :ok = :gen_tcp.close(listener)

      assert Workspace.epmd_reachable?(~c"127.0.0.1", port) == false
    end

    test "epmd_reachable?/0 evaluates its real default args (localhost + the real epmd port)" do
      # Every test above passes both args explicitly; this exercises the
      # default-value expressions themselves. This sandbox has no epmd running
      # on the real port, so the 0-arity form takes the same false branch.
      # Pin ERL_EPMD_PORT to a port nothing listens on, so an ambient private
      # epmd (BT-5652) cannot flip the result.
      {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, ip: {127, 0, 0, 1}])
      {:ok, closed_port} = :inet.port(listener)
      :ok = :gen_tcp.close(listener)

      previous = System.get_env("ERL_EPMD_PORT")

      on_exit(fn ->
        if previous,
          do: System.put_env("ERL_EPMD_PORT", previous),
          else: System.delete_env("ERL_EPMD_PORT")
      end)

      System.put_env("ERL_EPMD_PORT", Integer.to_string(closed_port))
      refute Workspace.epmd_reachable?()
    end
  end

  describe "classify_unreachable/2 — readiness failure taxonomy (ADR 0097 Implementation §1c)" do
    test "epmd_absent when the names query itself failed" do
      assert Workspace.classify_unreachable(:beamtalk_workspace_spike@localhost, {:error, :x}) ==
               :epmd_absent
    end

    test "bad_cookie when epmd still knows about the target node" do
      names = {:ok, [{~c"beamtalk_workspace_spike", 45678}]}

      assert Workspace.classify_unreachable(:beamtalk_workspace_spike@localhost, names) ==
               :bad_cookie
    end

    test "dead_workspace when epmd has no record of the target node" do
      names = {:ok, [{~c"some_other_node", 45678}]}

      assert Workspace.classify_unreachable(:beamtalk_workspace_spike@localhost, names) ==
               :dead_workspace
    end

    test "dead_workspace when epmd's names list is empty" do
      assert Workspace.classify_unreachable(:beamtalk_workspace_spike@localhost, {:ok, []}) ==
               :dead_workspace
    end
  end

  describe "readiness/0 — full connectivity check against a real workspace (ADR 0097 §1c)" do
    # No stub here: readiness/0 forces real distribution (`ensure_distributed/0`
    # + `Node.connect/1`) plus a real RPC, so unlike the pure-logic describes
    # above this needs an actual workspace node and its cookie — the same
    # `:workspace`-gated CI job as `workspace_live_test.exs`. Excluded from the
    # default `mix test` run (see test_helper.exs).
    @describetag :workspace

    test "reports :ok with a version report when the workspace is reachable" do
      assert {:ok, report} = Workspace.readiness()
      assert %{runtime_version: _, protocol_version: _, otp_release: _, erts_version: _} = report
    end
  end

  describe "loopback_dist?/1 — shared ERL_EPMD_ADDRESS rule (BT-5127, BT-5185)" do
    test "with no -proto_dist the listener is pinned to IPv4 loopback" do
      assert Workspace.loopback_interface(:error) == {127, 0, 0, 1}
    end

    for %{"name" => name, "proto_dist" => protos, "interface" => family} <-
          @loopback_fixture["interface_cases"] do
      test "conformance (interface): #{name}" do
        arg =
          case unquote(protos) do
            [] -> :error
            ps -> {:ok, Enum.map(ps, &[String.to_charlist(&1)])}
          end

        expected =
          if unquote(family) == "ipv6", do: {0, 0, 0, 0, 0, 0, 0, 1}, else: {127, 0, 0, 1}

        assert Workspace.loopback_interface(arg) == expected
      end
    end

    # Shared with Rust `beamtalk_workspace::loopback_dist_for`: both read
    # tests/conformance/loopback_dist_conformance.json.
    for %{"name" => name, "value" => value, "pin" => pin} <- @loopback_fixture["cases"] do
      test "conformance: #{name}" do
        value = unquote(if value == :null, do: nil, else: value)
        assert Workspace.loopback_dist?(value) == unquote(pin)
      end
    end
  end
end
