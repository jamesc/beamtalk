# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.FacadeTest do
  # Swaps the global :workspace_client, so not async.
  use ExUnit.Case, async: false

  alias BtAttach.Facade

  # A fake workspace client that records every call (and makes no dist call), so
  # we can assert both routing and the "off-list op makes no dist call" property.
  defmodule RecordingClient do
    def calls, do: Process.get(:facade_calls, [])
    defp record(entry), do: Process.put(:facade_calls, [entry | Process.get(:facade_calls, [])])

    def eval(pid, code), do: record({:eval, pid, code}) && {:ok, :term, "", []}
    def inspect_value(term), do: record({:inspect, term}) && {:ok, %{a: 1}}
    def list_bindings(pid), do: record({:bindings, pid}) && [{"x", 1}]
    def change_history, do: record({:changes}) && {:ok, [], false}
    def changes_and_turns, do: record({:changes_and_turns}) && {:ok, [], false, %{}}

    # BT-5199: the wire `kill`, `actors` and `sessions` operations.
    def kill_actor(term), do: record({:kill, term}) && :ok
    def actors, do: record({:actors}) && {:ok, []}
    def crashes, do: record({:crashes}) && {:ok, []}
    def subscribe_crashes(pid), do: record({:sub_crashes, pid}) && :ok
    def sessions, do: record({:sessions}) && {:ok, [%{id: "s1"}]}

    # BT-5825: the Processes pane's tree (per scope) and node list.
    def supervision_tree, do: record({:supervision_tree, "default"}) && {:ok, [], false}

    def running, do: record({:running, :default}) && {:ok, %{rows: []}}
    def running_system, do: record({:running, :system}) && {:ok, %{rows: []}}

    def flush(opts \\ []), do: record({:flush, opts}) && {:ok, %{}}

    # The author last, as in every authored op below: the audit tests read it there.
    def save_method(c, s, src, side, author, base \\ nil),
      do: record({:save, c, s, src, side, base, author}) && {:ok, c}

    def load_source(pid, src), do: record({:load_source, pid, src}) && {:ok, [], []}

    # ADR 0082 Phase 5 (BT-2293): the New File + ChangeLog revert affordances.
    # `side` (ADR 0112, BT-3187): the entry's disambiguating side, or nil.
    def new_class(src, path, author), do: record({:new_class, src, path, author}) && {:ok, path}

    def save_class_comment(c, text, base, author),
      do: record({:save_class_comment, c, text, base, author}) && {:ok, c}

    def revert(c, s, side), do: record({:revert, c, s, side}) && {:ok, c, [7]}

    def put_back_entries(seqs),
      do: record({:put_back_entries, seqs}) && {:ok, length(seqs), []}

    def revert_entries(seqs), do: record({:revert_entries, seqs}) && {:ok, length(seqs), [], seqs}
    # BT-5728: the structural refactors. Each records its ChangeLog author
    # last, as the save calls above do.
    def remove_method(c, s, side, author),
      do: record({:remove_method, c, s, side, author}) && {:ok, []}

    def remove_class(c, author), do: record({:remove_class, c, author}) && {:ok, []}
    def rename_class(c, n, author), do: record({:rename_class, c, n, author}) && {:ok, []}

    def rename_method(c, s, n, side, author),
      do: record({:rename_method, c, s, n, side, author}) && {:ok, []}

    def subscribe_transcript(pid), do: record({:sub_t, pid}) && :ok
    def subscribe_bindings(pid), do: record({:sub_b, pid}) && :ok

    # ADR 0095 §5 (BT-2489): the live-Inspector per-object tracking ops.
    def subscribe_object_changes(term, pid), do: record({:sub_obj, term, pid}) && :ok
    def unsubscribe_object_changes(term, pid), do: record({:unsub_obj, term, pid}) && :ok
    def pid_stats(term), do: record({:pid_stats, term}) && {:ok, %{"alive" => true}}

    # ADR 0095 (BT-2488): the four browse ops.
    def browse_classes, do: record({:browse_classes}) && {:value, [%{"name" => "Counter"}]}

    def browse_protocols(class, side),
      do: record({:browse_protocols, class, side}) && {:value, %{"class" => class}}

    def browse_method_source(class, side, selector),
      do: record({:browse_method_source, class, side, selector}) && {:value, %{"source" => "x"}}

    def browse_class_definition(class),
      do: record({:browse_class_definition, class}) && {:value, %{"class" => class}}

    # BT-2648: native-modules enumeration + a module-keyed native source view.
    def browse_native_modules,
      do: record({:browse_native_modules}) && {:value, [%{"module" => "beamtalk_http_client"}]}

    def browse_native_module_source(module),
      do:
        record({:browse_native_module_source, module}) && {:value, %{"backing_module" => module}}

    def project_text(name), do: record({:project_text, name}) && {:ok, %{text: ""}}
    def packages, do: record({:packages}) && {:ok, [%{"name" => "http"}]}
    def package_readme(package), do: record({:package_readme, package}) && {:ok, nil}

    # BT-2903 (ADR 0108 Phase 8): the "Type Aliases" browse op.
    def browse_type_aliases,
      do: record({:browse_type_aliases}) && {:value, [%{"name" => "RestartStrategy"}]}

    # BT-3314: the read-only alias source view.
    def browse_alias_source(name, package),
      do: record({:browse_alias_source, name, package}) && {:value, %{"name" => name}}

    # BT-2495: the navigation aids — senders/implementors (nav-query) + the
    # symbol index (nav-symbols).
    def senders_of(selector),
      do: record({:senders_of, selector}) && {:value, %{"sites" => []}}

    def implementors_of(selector),
      do: record({:implementors_of, selector}) && {:value, %{"sites" => []}}

    # BT-4455: go-to-definition's keyword-selector resolver (nav-query kind).
    def keyword_selector_at(code, context),
      do: record({:keyword_selector_at, code, context}) && {:value, %{"selector" => "a:b:"}}

    # BT-2639: the classes that conform to a protocol (a nav-query kind).
    def conforming_classes_of(protocol),
      do: record({:conforming_classes_of, protocol}) && {:value, %{"sites" => []}}

    def type_users_of(name),
      do: record({:type_users_of, name}) && {:value, %{"sites" => []}}

    # BT-2669: native-module callers (reverse FFI nav-query kind).
    def callers_of_native_module(module),
      do: record({:callers_of_native_module, module}) && {:value, %{"sites" => []}}

    def symbol_index(scope),
      do: record({:symbol_index, scope}) && {:value, %{"classes" => []}}

    # BT-2544: backend-driven autocomplete for the CodeMirror editors.
    def complete(pid, code, _self),
      do: record({:complete, pid, code}) && {:ok, ["size", "sizeWith:"]}

    # BT-2555: live-image hover docs for the CodeMirror editors.
    def hover(pid, code, context),
      do: record({:hover, pid, code, context}) && {:ok, "== Integer < Number =="}

    def statements(pid, code), do: record({:statements, pid, code}) && {:ok, [code]}

    def input_finished(pid, code), do: record({:input_finished, pid, code}) && {:ok, false}
    def command(line), do: record({:command, line}) && {:ok, %{"kind" => "unknown"}}
    def erlang_help(module, function), do: record({:erlang_help, module, function}) && {:ok, "t"}

    # BT-2556: parse-only diagnostics for the CodeMirror editors. BT-2569: `mode`
    # selects the parse grammar ("expression" | "method").
    def diagnostics(pid, code, mode),
      do:
        record({:diagnostics, pid, code, mode}) &&
          {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}

    # BT-2557: test-runner pane — discovery + run.
    def project_tests(params),
      do: record({:project_tests, params}) && {:value, %{"state" => "ready", "broken" => []}}

    def run_tests(class, run),
      do:
        record({:run_tests, class, run}) &&
          {:ok,
           %{
             "total" => 1,
             "passed" => 1,
             "failed" => 0,
             "skipped" => 0,
             "duration" => 0.1,
             "tests" => [
               %{"name" => "testOne", "class" => "FooTest", "status" => "pass", "detail" => ""}
             ]
           }}

    def start_tests(run, of, program),
      do: record({:start_tests, run, of, program}) && {:ok, %{"number" => 1}}

    def test_run(number, wait), do: record({:test_run, number, wait}) && {:ok, %{"number" => 1}}
    def test_runs, do: record({:test_runs}) && {:ok, []}
    def subscribe_test_runs(pid), do: record({:subscribe_test_runs, pid}) && :ok

    # BT-2557: load the project's test/ files into the live image.
    def start_loading_tests(run, class),
      do: record({:start_loading_tests, run, class}) && {:ok, %{"run" => run}}

    def load_tests(run),
      do:
        record({:load_tests, run}) &&
          {:ok, %{"classes" => ["FooTest"], "errors" => [], "summary" => "Reloaded 1 of 1 files"}}

    def load_project(pid, run),
      do: record({:load_project, pid, run}) && {:ok, %{"classes" => [], "errors" => []}}

    # BT-5728: the test-runner Stop.
    def cancel_tests(run), do: record({:cancel_tests, run}) && {:ok, 1}

    # BT-2586: the git ops — read ops (status/diff/log) + mutating ops
    # (stage/unstage/commit/revert).
    def git_status,
      do: record({:git_status}) && {:ok, %{branch: "main", files: []}}

    def git_diff(path),
      do: record({:git_diff, path}) && {:ok, %{worktree: "", staged: ""}}

    def git_log(count),
      do: record({:git_log, count}) && {:ok, []}

    def git_stage(path), do: record({:git_stage, path}) && {:ok, nil}
    def git_unstage(path), do: record({:git_unstage, path}) && {:ok, nil}
    def git_commit(message, branch), do: record({:git_commit, message, branch}) && {:ok, nil}

    def git_branch,
      do: record({:git_branch}) && {:ok, %{name: "main", remote: "origin", main: "main"}}

    def git_new_branch(name),
      do: record({:git_new_branch, name}) && {:ok, %{name: name, hook: nil}}

    def git_push(branch, main_too),
      do: record({:git_push, branch, main_too}) && {:ok, %{pushed: true}}

    def git_revert_file(path), do: record({:git_revert_file, path}) && {:ok, nil}

    # BT-2590: the autoflush flag read returns a bare boolean (not a tuple).
    def autoflush, do: record({:autoflush}) && true
    def project, do: record({:project}) && %{name: "bank"}
    def application, do: record({:application}) && %{state: "failed", name: "bank"}
    def start_application, do: record({:start_application}) && {:ok, %{state: "running"}}
  end

  setup do
    Application.put_env(:bt_attach, :workspace_client, RecordingClient)
    Process.put(:facade_calls, [])
    on_exit(fn -> Application.delete_env(:bt_attach, :workspace_client) end)
    :ok
  end

  describe "vocabulary + capability classes (RBAC substrate, BT-2421)" do
    test "catalog covers the ADR 0091 op surface with correct capabilities" do
      assert Facade.capability(:eval) == :change
      assert Facade.capability(:save) == :change
      # ADR 0082 Phase 5 (BT-2293): New File + revert install/run code → :change.
      assert Facade.capability(:new_class) == :change
      assert Facade.capability(:revert) == :change
      assert Facade.capability(:flush) == :save
      assert Facade.capability(:reload) == :change
      # BT-2557: running tests evaluates code → :change; discovery is :read.
      assert Facade.capability(:run_tests) == :change
      # BT-2557: loading test files compiles + loads user code → :change.
      assert Facade.capability(:load_tests) == :change
      # BT-2670: saving a project native compiles + reloads + writes to disk →
      # :save (Owner-only, like flush).

      for read <- ~w(inspect bindings actors crashes subscribe_crashes complete hover
                     diagnostics
                     subscribe_transcript subscribe_bindings
                     subscribe_classes
                     subscribe_object unsubscribe_object pid_stats
                     browse_classes browse_protocols browse_method_source
                     browse_class_definition browse_native_source
                     browse_native_modules browse_native_module_source browse_type_aliases
                     browse_alias_source
                     project_tests
                     senders implementors conforming_classes type_users
                     callers_of_native_module keyword_selector symbols
                     git_status git_diff git_log git_branch
                     autoflush project project_text packages package_readme)a do
        assert Facade.capability(read) == :read, "#{read} should be :read"
      end

      # BT-2586: the mutating git ops alter the index/working tree/history → :save.
      for save <- ~w(git_stage git_unstage git_commit git_new_branch git_push git_revert_file)a do
        assert Facade.capability(save) == :save, "#{save} should be :save"
      end

      assert Facade.capability(:kill) == :admin
      # BT-5206: cookie rotation belongs in the release tooling, not the editor.
      refute Facade.known?(:rotate_cookie)
    end

    test "known?/1 and an unknown op" do
      assert Facade.known?(:eval)
      refute Facade.known?(:os_cmd)
      assert Facade.capability(:os_cmd) == nil
    end
  end

  describe "dispatch" do
    test "an off-vocabulary op is refused with no dist call" do
      assert Facade.dispatch(:os_cmd, %{module: :os, function: :cmd, args: ["rm -rf /"]}) ==
               {:error, :forbidden_op}

      # The crux: the workspace client was NEVER invoked.
      assert RecordingClient.calls() == []
    end

    test "in-vocabulary ops route to the client and return its live term verbatim" do
      assert Facade.dispatch(:eval, %{session_pid: self(), code: "3 + 4"}) == {:ok, :term, "", []}

      assert Facade.dispatch(:inspect, %{term: {:beamtalk_object, :C, :c, self()}}) ==
               {:ok, %{a: 1}}

      assert Facade.dispatch(:bindings, %{session_pid: self()}) == [{"x", 1}]
      assert Facade.dispatch(:changes, %{}) == {:ok, [], false}
      assert Facade.dispatch(:flush, %{}) == {:ok, %{}}
      assert Facade.dispatch(:save, %{class: "C", selector: "m", source: "m => 1"}) == {:ok, "C"}
      assert Facade.dispatch(:subscribe_transcript, %{pid: self()}) == :ok
      assert Facade.dispatch(:subscribe_bindings, %{pid: self()}) == :ok

      recorded = RecordingClient.calls() |> Enum.map(&elem(&1, 0)) |> MapSet.new()

      assert recorded ==
               MapSet.new([:eval, :inspect, :bindings, :changes, :flush, :save, :sub_t, :sub_b])
    end

    test "a dropped op is forbidden, and a known op with unusable params is not a dist call" do
      # BT-5206: `rotate_cookie` left the vocabulary, so it is off-catalog.
      assert Facade.dispatch(:rotate_cookie, %{}) == {:error, :forbidden_op}

      # A known op whose params no clause accepts must not silently no-op or hit
      # the client.
      assert Facade.dispatch(:eval, %{}) == {:error, {:unsupported_op, :eval}}
      assert RecordingClient.calls() == []
    end

    test "kill and actors route to the client's wire operations (BT-5199)" do
      term = {:beamtalk_object, :Counter, :counter, self()}

      assert Facade.dispatch(:kill, %{term: term}) == :ok
      assert Facade.dispatch(:actors, %{}) == {:ok, []}

      assert Enum.reverse(RecordingClient.calls()) == [{:kill, term}, {:actors}]
    end

    # BT-5728: ops with no caller in the editor left the vocabulary.
    test "the ops nothing called are gone" do
      for op <- ~w(info load_source sessions subscribe_actors)a do
        assert Facade.dispatch(op, %{session_pid: self(), pid: self()}) == {:error, :forbidden_op}
      end

      assert RecordingClient.calls() == []
    end

    test "an Observer reads what the project runs, not what the system does (BT-7572)" do
      observer = %{role: :observer}
      assert Facade.dispatch(:running, %{}, observer) == {:ok, %{rows: []}}
      assert Facade.dispatch(:running_system, %{}, observer) == {:error, :unauthorized}
      assert Facade.dispatch(:running_system, %{}, %{role: :owner}) == {:ok, %{rows: []}}
      assert Facade.dispatch(:processes, %{}, observer) == {:ok, [], false}

      assert Enum.reverse(RecordingClient.calls()) == [
               {:running, :default},
               {:running, :system},
               {:supervision_tree, "default"}
             ]
    end

    test "an Observer may list actors but not kill one (kill is :admin)" do
      term = {:beamtalk_object, :Counter, :counter, self()}
      observer = %{role: :observer}

      assert Facade.dispatch(:kill, %{term: term}, observer) == {:error, :unauthorized}
      assert Facade.dispatch(:actors, %{}, observer) == {:ok, []}
      assert RecordingClient.calls() == [{:actors}]
    end
  end

  test "an Observer may read the actors that crashed, and hear of the next (BT-7386)" do
    observer = %{role: :observer}
    assert Facade.dispatch(:crashes, %{}, observer) == {:ok, []}
    assert Facade.dispatch(:subscribe_crashes, %{pid: self()}, observer) == :ok
  end

  describe "live-Inspector per-object tracking ops (ADR 0095 §5 / BT-2489)" do
    test "subscribe/unsubscribe/pid_stats route to the client and return its term" do
      term = {:beamtalk_object, :Counter, :counter, self()}

      assert Facade.dispatch(:subscribe_object, %{term: term, pid: self()}) == :ok
      assert Facade.dispatch(:unsubscribe_object, %{term: term, pid: self()}) == :ok
      assert Facade.dispatch(:pid_stats, %{term: term}) == {:ok, %{"alive" => true}}

      recorded = RecordingClient.calls() |> Enum.map(&elem(&1, 0)) |> MapSet.new()
      assert recorded == MapSet.new([:sub_obj, :unsub_obj, :pid_stats])
    end

    test "the observer role may track objects (read capability)" do
      observer = %{role: :observer}
      term = {:beamtalk_object, :Counter, :counter, self()}

      assert Facade.dispatch(:subscribe_object, %{term: term, pid: self()}, observer) == :ok
      assert Facade.dispatch(:pid_stats, %{term: term}, observer) == {:ok, %{"alive" => true}}
    end
  end

  describe "browse ops (ADR 0095 / BT-2488)" do
    test "the four browse ops route to the client and return the live term verbatim" do
      assert Facade.dispatch(:browse_classes, %{}) == {:value, [%{"name" => "Counter"}]}

      assert Facade.dispatch(:browse_protocols, %{class: "Counter", side: "instance"}) ==
               {:value, %{"class" => "Counter"}}

      assert Facade.dispatch(:browse_method_source, %{
               class: "Counter",
               side: "instance",
               selector: "increment"
             }) == {:value, %{"source" => "x"}}

      assert Facade.dispatch(:browse_class_definition, %{class: "Counter"}) ==
               {:value, %{"class" => "Counter"}}

      recorded = RecordingClient.calls() |> Enum.map(&elem(&1, 0)) |> MapSet.new()

      assert recorded ==
               MapSet.new([
                 :browse_classes,
                 :browse_protocols,
                 :browse_method_source,
                 :browse_class_definition
               ])
    end

    test "browse_protocols side defaults to instance when omitted" do
      assert Facade.dispatch(:browse_protocols, %{class: "Counter"}) ==
               {:value, %{"class" => "Counter"}}

      assert {:browse_protocols, "Counter", "instance"} in RecordingClient.calls()
    end

    test "project_text routes the name, also for an Observer's read" do
      assert Facade.dispatch(:project_text, %{name: "README.md"}) == {:ok, %{text: ""}}
      assert {:project_text, "README.md"} in RecordingClient.calls()
    end

    test "package_readme routes the package, also for an Observer's read" do
      assert Facade.dispatch(:package_readme, %{package: "http"}) == {:ok, nil}
      assert {:package_readme, "http"} in RecordingClient.calls()
    end

    test "packages routes with no params, also for an Observer's read" do
      assert Facade.dispatch(:packages, %{}) == {:ok, [%{"name" => "http"}]}
      assert {:packages} in RecordingClient.calls()
    end

    # BT-2648: the native-modules enumeration + module-keyed native source view.
    test "browse_native_modules routes with no params and returns the live term" do
      assert Facade.dispatch(:browse_native_modules, %{}) ==
               {:value, [%{"module" => "beamtalk_http_client"}]}

      assert {:browse_native_modules} in RecordingClient.calls()
    end

    test "browse_native_module_source passes the module through" do
      assert Facade.dispatch(:browse_native_module_source, %{module: "beamtalk_http_client"}) ==
               {:value, %{"backing_module" => "beamtalk_http_client"}}

      assert {:browse_native_module_source, "beamtalk_http_client"} in RecordingClient.calls()
    end

    test "browse_native_module_source with a non-binary module is invalid params" do
      assert Facade.dispatch(:browse_native_module_source, %{module: 123}) ==
               {:error, :invalid_params}
    end

    # BT-2903 (ADR 0108 Phase 8): the "Type Aliases" browse op.
    test "browse_type_aliases routes with no params and returns the live term" do
      assert Facade.dispatch(:browse_type_aliases, %{}) ==
               {:value, [%{"name" => "RestartStrategy"}]}

      assert {:browse_type_aliases} in RecordingClient.calls()
    end

    # BT-3314: the read-only alias source view.
    test "browse_alias_source passes the name and package through" do
      assert Facade.dispatch(:browse_alias_source, %{
               name: "RestartStrategy",
               package: "my_app"
             }) ==
               {:value, %{"name" => "RestartStrategy"}}

      assert {:browse_alias_source, "RestartStrategy", "my_app"} in RecordingClient.calls()
    end

    test "browse_alias_source with no package param passes nil through" do
      assert Facade.dispatch(:browse_alias_source, %{name: "RestartStrategy"}) ==
               {:value, %{"name" => "RestartStrategy"}}

      assert {:browse_alias_source, "RestartStrategy", nil} in RecordingClient.calls()
    end

    test "browse_alias_source with a non-binary name is invalid params" do
      assert Facade.dispatch(:browse_alias_source, %{name: 123}) ==
               {:error, :invalid_params}
    end

    test "the observer role may browse (read capability) but not eval" do
      observer = %{role: :observer}

      assert Facade.dispatch(:browse_classes, %{}, observer) == {:value, [%{"name" => "Counter"}]}

      assert Facade.dispatch(:browse_class_definition, %{class: "Counter"}, observer) ==
               {:value, %{"class" => "Counter"}}

      assert Facade.dispatch(:browse_type_aliases, %{}, observer) ==
               {:value, [%{"name" => "RestartStrategy"}]}

      # The same role is denied a change op, with no dist call.
      assert Facade.dispatch(:eval, %{session_pid: self(), code: "1"}, observer) ==
               {:error, :unauthorized}

      refute Enum.any?(RecordingClient.calls(), &(elem(&1, 0) == :eval))
    end
  end

  describe "navigation aids (Senders/Implementors + symbols, BT-2495)" do
    test "senders/implementors/symbols route to the client and return the live term" do
      assert Facade.dispatch(:senders, %{selector: "increment"}) == {:value, %{"sites" => []}}

      assert Facade.dispatch(:implementors, %{selector: "increment"}) ==
               {:value, %{"sites" => []}}

      assert Facade.dispatch(:symbols, %{scope: "all"}) == {:value, %{"classes" => []}}

      recorded = RecordingClient.calls() |> Enum.map(&elem(&1, 0)) |> MapSet.new()
      assert recorded == MapSet.new([:senders_of, :implementors_of, :symbol_index])
    end

    test "senders/implementors pass the selector and symbols passes the scope through" do
      Facade.dispatch(:senders, %{selector: "at:put:"})
      Facade.dispatch(:implementors, %{selector: "printOn:"})
      Facade.dispatch(:symbols, %{scope: "user"})

      assert {:senders_of, "at:put:"} in RecordingClient.calls()
      assert {:implementors_of, "printOn:"} in RecordingClient.calls()
      assert {:symbol_index, "user"} in RecordingClient.calls()
    end

    test "symbols defaults to the all scope when omitted" do
      assert Facade.dispatch(:symbols, %{}) == {:value, %{"classes" => []}}
      assert {:symbol_index, "all"} in RecordingClient.calls()
    end

    test "a non-binary selector is invalid params, with no dist call" do
      assert Facade.dispatch(:senders, %{selector: :increment}) == {:error, :invalid_params}
      assert Facade.dispatch(:implementors, %{selector: 42}) == {:error, :invalid_params}
      assert RecordingClient.calls() == []
    end

    test "the observer role may use the navigation aids (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:senders, %{selector: "increment"}, observer) ==
               {:value, %{"sites" => []}}

      assert Facade.dispatch(:implementors, %{selector: "increment"}, observer) ==
               {:value, %{"sites" => []}}

      assert Facade.dispatch(:symbols, %{scope: "all"}, observer) == {:value, %{"classes" => []}}
    end
  end

  describe "conforming classes and type users (BT-2639, BT-7360)" do
    test "conforming_classes routes to the client and returns the live term" do
      assert Facade.dispatch(:conforming_classes, %{protocol: "Printable"}) ==
               {:value, %{"sites" => []}}

      assert Enum.map(RecordingClient.calls(), &elem(&1, 0)) == [:conforming_classes_of]
    end

    test "the protocol name is passed through" do
      Facade.dispatch(:conforming_classes, %{protocol: "TimeoutToken"})

      assert {:conforming_classes_of, "TimeoutToken"} in RecordingClient.calls()
    end

    test "type_users asks the client for the name, and only for text" do
      assert Facade.dispatch(:type_users, %{name: "StageMode"}) == {:value, %{"sites" => []}}
      assert {:type_users_of, "StageMode"} in RecordingClient.calls()
      assert Facade.dispatch(:type_users, %{name: :StageMode}) == {:error, :invalid_params}
    end

    test "a non-binary protocol is invalid params, with no dist call" do
      assert Facade.dispatch(:conforming_classes, %{protocol: :Printable}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:conforming_classes, %{protocol: 42}) == {:error, :invalid_params}
      assert RecordingClient.calls() == []
    end

    test "the observer role may ask for them (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:conforming_classes, %{protocol: "Printable"}, observer) ==
               {:value, %{"sites" => []}}
    end
  end

  describe "native-module callers (reverse FFI nav, BT-2669)" do
    test "keyword_selector routes the editor context to the client (BT-4455)" do
      assert Facade.dispatch(:keyword_selector, %{code: "X a:", suffix: " 1 b: 2"}) ==
               {:value, %{"selector" => "a:b:"}}

      assert {:keyword_selector_at, "X a:", %{before: "", suffix: " 1 b: 2"}} in RecordingClient.calls()
    end

    test "keyword_selector rejects a bad shape with no client call (BT-4455)" do
      assert Facade.dispatch(:keyword_selector, %{code: 42}) == {:error, :invalid_params}

      assert Facade.dispatch(:keyword_selector, %{code: "x", suffix: :nope}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "callers_of_native_module routes to the client and returns the live term" do
      assert Facade.dispatch(:callers_of_native_module, %{module: "lists"}) ==
               {:value, %{"sites" => []}}

      assert {:callers_of_native_module, "lists"} in RecordingClient.calls()
    end

    test "a non-binary module is invalid params, with no dist call" do
      assert Facade.dispatch(:callers_of_native_module, %{module: :lists}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role may use the native-module callers view (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:callers_of_native_module, %{module: "lists"}, observer) ==
               {:value, %{"sites" => []}}
    end
  end

  describe "git ops (ADR 0082 / BT-2586)" do
    test "read ops route to the client and return its term verbatim" do
      assert Facade.dispatch(:git_status, %{}) == {:ok, %{branch: "main", files: []}}

      assert Facade.dispatch(:git_diff, %{path: "src/foo.bt"}) ==
               {:ok, %{worktree: "", staged: ""}}

      assert Facade.dispatch(:git_log, %{count: 5}) == {:ok, []}

      assert {:git_diff, "src/foo.bt"} in RecordingClient.calls()
      assert {:git_log, 5} in RecordingClient.calls()
    end

    test "git_log defaults to 20 commits when count is omitted" do
      assert Facade.dispatch(:git_log, %{}) == {:ok, []}
      assert {:git_log, 20} in RecordingClient.calls()
    end

    test "flush forwards its scope and confirmation as client opts, and nothing else (BT-5204)" do
      assert Facade.dispatch(:flush, %{class: "Foo", confirm_destructive: true, junk: 1}) ==
               {:ok, %{}}

      flushes = fn -> for {:flush, opts} <- RecordingClient.calls(), do: Enum.sort(opts) end
      assert flushes.() == [[class: "Foo", confirm_destructive: true]]

      assert Facade.dispatch(:flush, %{}) == {:ok, %{}}
      assert Enum.sort(flushes.()) == [[], [class: "Foo", confirm_destructive: true]]
    end

    test "autoflush routes to the client and returns the bare boolean (BT-2590)" do
      assert Facade.dispatch(:autoflush, %{}) == true
      assert {:autoflush} in RecordingClient.calls()
    end

    test "the observer role may read autoflush (read capability, BT-2590)" do
      assert Facade.dispatch(:autoflush, %{}, %{role: :observer}) == true
      assert {:autoflush} in RecordingClient.calls()
    end

    test "the observer role may read the project" do
      assert Facade.dispatch(:project, %{}, %{role: :observer}) == %{name: "bank"}
      assert {:project} in RecordingClient.calls()
    end

    test "an observer sees how the application is, and can't start it (BT-7373)" do
      observer = %{role: :observer}
      assert Facade.dispatch(:application, %{}, observer) == %{state: "failed", name: "bank"}
      assert Facade.dispatch(:start_application, %{}, observer) == {:error, :unauthorized}
      refute {:start_application} in RecordingClient.calls()

      assert Facade.dispatch(:start_application, %{}) == {:ok, %{state: "running"}}
    end

    test "mutating ops route to the client and pass their arg through" do
      assert Facade.dispatch(:git_stage, %{path: "a.bt"}) == {:ok, nil}
      assert Facade.dispatch(:git_unstage, %{path: "a.bt"}) == {:ok, nil}
      assert Facade.dispatch(:git_commit, %{message: "wip", branch: "main"}) == {:ok, nil}
      assert {:ok, %{name: "fix"}} = Facade.dispatch(:git_new_branch, %{name: "fix"})
      assert Facade.dispatch(:git_revert_file, %{path: "a.bt"}) == {:ok, nil}

      assert {:git_stage, "a.bt"} in RecordingClient.calls()
      assert {:git_unstage, "a.bt"} in RecordingClient.calls()
      assert {:git_commit, "wip", "main"} in RecordingClient.calls()
      assert {:git_new_branch, "fix"} in RecordingClient.calls()
      assert {:git_revert_file, "a.bt"} in RecordingClient.calls()
    end

    test "a bad shape is invalid params, with no dist call" do
      assert Facade.dispatch(:git_diff, %{path: 42}) == {:error, :invalid_params}
      assert Facade.dispatch(:git_log, %{count: 0}) == {:error, :invalid_params}
      commit = %{message: :nope, branch: "main"}
      assert Facade.dispatch(:git_commit, commit) == {:error, :invalid_params}
      commit = %{message: "wip", branch: nil}
      assert Facade.dispatch(:git_commit, commit) == {:error, :invalid_params}
      assert Facade.dispatch(:git_new_branch, %{name: nil}) == {:error, :invalid_params}

      assert Facade.dispatch(:git_push, %{branch: nil, main_too: false}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:git_push, %{branch: "x", main_too: "yes"}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:git_stage, %{path: nil}) == {:error, :invalid_params}
      assert RecordingClient.calls() == []
    end

    test "the observer role may inspect git but not mutate it" do
      observer = %{role: :observer}

      # Read ops are visible to the Observer.
      assert Facade.dispatch(:git_status, %{}, observer) == {:ok, %{branch: "main", files: []}}
      assert Facade.dispatch(:git_log, %{count: 5}, observer) == {:ok, []}

      assert Facade.dispatch(:git_diff, %{path: "src/foo.bt"}, observer) ==
               {:ok, %{worktree: "", staged: ""}}

      # Mutating ops are denied, with no dist call.
      assert Facade.dispatch(:git_stage, %{path: "a.bt"}, observer) == {:error, :unauthorized}
      assert Facade.dispatch(:git_unstage, %{path: "a.bt"}, observer) == {:error, :unauthorized}
      commit = %{message: "wip", branch: "main"}
      assert Facade.dispatch(:git_commit, commit, observer) == {:error, :unauthorized}
      assert Facade.dispatch(:git_new_branch, %{name: "x"}, observer) == {:error, :unauthorized}

      assert Facade.dispatch(:git_push, %{branch: "x", main_too: false}, observer) ==
               {:error, :unauthorized}

      assert {:ok, %{name: "main"}} = Facade.dispatch(:git_branch, %{}, observer)

      assert Facade.dispatch(:git_revert_file, %{path: "a.bt"}, observer) ==
               {:error, :unauthorized}

      refute Enum.any?(
               RecordingClient.calls(),
               &(elem(&1, 0) in ~w(git_stage git_unstage git_commit git_new_branch
                                   git_push git_revert_file)a)
             )
    end

    test "a push is only for a front that nobody else can reach" do
      push = fn -> Facade.dispatch(:git_push, %{branch: "x", main_too: false}) end
      assert push.() == {:ok, %{pushed: true}}

      endpoint = Application.get_env(:bt_attach, BtAttachWeb.Endpoint)
      oidc = Application.get_env(:bt_attach, :oidc)

      on_exit(fn ->
        Application.put_env(:bt_attach, BtAttachWeb.Endpoint, endpoint)
        Application.put_env(:bt_attach, :oidc, oidc)
      end)

      Application.put_env(:bt_attach, :oidc, %{issuer: "https://idp"})
      assert push.() == {:error, :push_not_here}

      Application.put_env(:bt_attach, :oidc, nil)
      http = Keyword.put(endpoint[:http] || [], :ip, {0, 0, 0, 0})
      Application.put_env(:bt_attach, BtAttachWeb.Endpoint, Keyword.put(endpoint, :http, http))
      assert push.() == {:error, :push_not_here}

      assert Enum.count(RecordingClient.calls(), &(elem(&1, 0) == :git_push)) == 1
    end
  end

  describe "backend-driven autocomplete (BT-2544)" do
    test "complete routes to the client and passes the session pid + line through" do
      assert Facade.dispatch(:complete, %{session_pid: self(), code: "Integer fa"}) ==
               {:ok, ["size", "sizeWith:"]}

      assert {:complete, self(), "Integer fa"} in RecordingClient.calls()
    end

    test "a bad shape is invalid params, with no dist call" do
      # Non-pid session, non-binary code → no completion round-trip.
      assert Facade.dispatch(:complete, %{session_pid: :nope, code: "x"}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:complete, %{session_pid: self(), code: 42}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role may complete (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:complete, %{session_pid: self(), code: "s"}, observer) ==
               {:ok, ["size", "sizeWith:"]}
    end
  end

  describe "live-image hover (BT-2555)" do
    test "hover routes to the client and passes the session pid + line through" do
      assert Facade.dispatch(:hover, %{session_pid: self(), code: "Integer"}) ==
               {:ok, "== Integer < Number =="}

      assert {:hover, self(), "Integer", %{before: "", suffix: ""}} in RecordingClient.calls()
    end

    test "hover passes the editor context through for keyword-selector hover (BT-4343)" do
      assert Facade.dispatch(:hover, %{
               session_pid: self(),
               code: "  options:",
               before: "Fetcher fetch: u\n",
               suffix: " o"
             }) == {:ok, "== Integer < Number =="}

      assert {:hover, self(), "  options:", %{before: "Fetcher fetch: u\n", suffix: " o"}} in RecordingClient.calls()
    end

    test "hover passes the edited method's class and side through (BT-4463)" do
      assert Facade.dispatch(:hover, %{
               session_pid: self(),
               code: "self size",
               class: "Counter",
               side: "class"
             }) == {:ok, "== Integer < Number =="}

      assert {:hover, self(), "self size",
              %{before: "", suffix: "", class: "Counter", side: "class"}} in RecordingClient.calls()

      # A half-specified class context is dropped rather than forwarded.
      Facade.dispatch(:hover, %{session_pid: self(), code: "self size", class: "Counter"})
      assert {:hover, self(), "self size", %{before: "", suffix: ""}} in RecordingClient.calls()
    end

    test "a bad shape is invalid params, with no dist call" do
      assert Facade.dispatch(:hover, %{session_pid: :nope, code: "x"}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:hover, %{session_pid: self(), code: 42}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:hover, %{session_pid: self(), code: "x", suffix: 42}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:hover, %{session_pid: self(), code: "x", before: :nope}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role may hover (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:hover, %{session_pid: self(), code: "Integer"}, observer) ==
               {:ok, "== Integer < Number =="}
    end
  end

  test "statements routes to the client, for the Observer too (BT-7041)" do
    assert Facade.capability(:statements) == :read
    assert Facade.dispatch(:statements, %{session_pid: self(), code: "1"}) == {:ok, ["1"]}
    assert {:statements, self(), "1"} in RecordingClient.calls()
    assert Facade.dispatch(:statements, %{session_pid: self()}) == {:error, :invalid_params}
  end

  test "command and erlang_help route to the client, for the Observer too (BT-7358)" do
    assert Facade.capability(:command) == :read
    assert Facade.dispatch(:command, %{line: ":x"}) == {:ok, %{"kind" => "unknown"}}
    assert Facade.dispatch(:command, %{}) == {:error, :invalid_params}
    assert Facade.capability(:erlang_help) == :read
    assert Facade.dispatch(:erlang_help, %{module: "lists", function: nil}) == {:ok, "t"}
    assert Facade.dispatch(:erlang_help, %{module: :lists}) == {:error, :invalid_params}
    assert [{:erlang_help, "lists", nil}, {:command, ":x"}] = RecordingClient.calls()
  end

  test "load_project routes to the client and changes, so not for the Observer (BT-7358)" do
    pid = self()
    assert Facade.capability(:load_project) == :change
    assert {:ok, _} = Facade.dispatch(:load_project, %{session_pid: pid, run: "r1"})
    assert [{:load_project, ^pid, "r1"}] = RecordingClient.calls()

    for bad <- [%{run: "r1"}, %{session_pid: pid, run: ""}, %{session_pid: "x"}],
        do: assert(Facade.dispatch(:load_project, bad) == {:error, :invalid_params})
  end

  test "input_finished routes to the client, for the Observer too (BT-7358)" do
    assert Facade.capability(:input_finished) == :read
    assert Facade.dispatch(:input_finished, %{session_pid: self(), code: "1 +"}) == {:ok, false}
    assert {:input_finished, self(), "1 +"} in RecordingClient.calls()
    assert Facade.dispatch(:input_finished, %{session_pid: self()}) == {:error, :invalid_params}
  end

  describe "parse-only diagnostics (BT-2556)" do
    test "diagnostics routes to the client and passes the buffer through" do
      assert Facade.dispatch(:diagnostics, %{session_pid: self(), code: "1 +"}) ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}

      # No `mode` given → the default "expression" grammar (the Workspace/REPL
      # editors).
      assert {:diagnostics, self(), "1 +", "expression"} in RecordingClient.calls()
    end

    test "diagnostics forwards the parse mode for a method that is edited (BT-2569)" do
      assert Facade.dispatch(:diagnostics, %{
               session_pid: self(),
               code: "decrement => self.value",
               mode: "method"
             }) ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}

      assert {:diagnostics, self(), "decrement => self.value", "method"} in RecordingClient.calls()
    end

    test "an unknown or non-binary mode normalises to expression at the facade (BT-2569)" do
      # The facade is the shared boundary: anything but "method" degrades to the
      # safe default, so a non-binary mode never reaches the `is_binary/1`-guarded
      # client call. Both an unknown string and a non-binary normalise to "expression".
      assert Facade.dispatch(:diagnostics, %{session_pid: self(), code: "x", mode: "bogus"}) ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}

      assert Facade.dispatch(:diagnostics, %{session_pid: self(), code: "x", mode: 42}) ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}

      calls = RecordingClient.calls()
      assert {:diagnostics, self(), "x", "expression"} in calls
      refute {:diagnostics, self(), "x", "bogus"} in calls
      refute {:diagnostics, self(), "x", 42} in calls
    end

    test "a bad shape is invalid params, with no dist call" do
      # Non-binary code or no session pid → no diagnostics round-trip.
      assert Facade.dispatch(:diagnostics, %{session_pid: self(), code: 42}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:diagnostics, %{session_pid: nil, code: "x"}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role may see diagnostics (read capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:diagnostics, %{session_pid: self(), code: "x"}, observer) ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "boom"}]}
    end
  end

  describe "test-runner pane (BT-2557)" do
    test "project_tests sends each kind with what it needs" do
      for {params, sent} <- [
            {%{kind: :classes}, %{"kind" => "classes"}},
            {%{kind: :load}, %{"kind" => "load"}},
            {%{kind: :senders, selector: "go"}, %{"kind" => "senders", "selector" => "go"}},
            {%{kind: :tests_of, class: "Foo"}, %{"kind" => "tests-of", "class" => "Foo"}},
            {%{kind: :class, class: "FooTest"}, %{"kind" => "class", "class" => "FooTest"}}
          ] do
        assert {:value, %{"state" => "ready"}} = Facade.dispatch(:project_tests, params)
        assert {:project_tests, sent} in RecordingClient.calls()
      end

      assert Facade.dispatch(:project_tests, %{kind: :senders}) == {:error, :invalid_params}

      assert Facade.dispatch(:project_tests, %{kind: :class, class: nil}) ==
               {:error, :invalid_params}
    end

    test "the observer role may see the tests (read capability)" do
      assert {:value, %{"state" => "ready"}} =
               Facade.dispatch(:project_tests, %{kind: :classes}, %{role: :observer})
    end

    test "run_tests with a class runs that class" do
      assert {:ok, %{"passed" => 1}} = Facade.dispatch(:run_tests, %{class: "FooTest"})
      assert {:run_tests, "FooTest", nil} in RecordingClient.calls()
    end

    test "run_tests with a nil class runs all" do
      assert {:ok, %{"total" => 1}} = Facade.dispatch(:run_tests, %{class: nil})
      assert {:run_tests, nil, nil} in RecordingClient.calls()
    end

    test "a bad class shape is invalid params, with no dist call" do
      assert Facade.dispatch(:run_tests, %{class: 42}) == {:error, :invalid_params}
      assert RecordingClient.calls() == []
    end

    test "the observer role may NOT run tests (change capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:run_tests, %{class: nil}, observer) == {:error, :unauthorized}
      assert RecordingClient.calls() == []
    end

    test "a load that belongs to the workspace has an id and may name a class (BT-7374)" do
      load = &Facade.dispatch(:load_tests, Map.put(&1, :background, true))
      assert load.(%{run: "r1"}) == {:ok, %{"run" => "r1"}}
      assert load.(%{run: "r2", class: "FooTest"}) == {:ok, %{"run" => "r2"}}
      assert {:start_loading_tests, "r1", nil} in RecordingClient.calls()
      assert {:start_loading_tests, "r2", "FooTest"} in RecordingClient.calls()

      for bad <- [%{}, %{run: ""}, %{run: "r3", class: 1}],
          do: assert(load.(bad) == {:error, :invalid_params})
    end

    test "load_tests routes to the client (BT-2557)" do
      assert {:ok, %{"classes" => ["FooTest"]}} = Facade.dispatch(:load_tests, %{})
      assert {:load_tests, nil} in RecordingClient.calls()
    end

    test "the observer role may NOT load tests (change capability)" do
      observer = %{role: :observer}

      assert Facade.dispatch(:load_tests, %{}, observer) == {:error, :unauthorized}
      assert RecordingClient.calls() == []
    end

    # BT-5728: a run carries the id Stop names, and Stop is an op.
    test "run_tests and load_tests pass the run id; cancel_tests stops by it" do
      assert {:ok, _} = Facade.dispatch(:run_tests, %{class: "FooTest", run: "r1"})
      assert {:ok, _} = Facade.dispatch(:load_tests, %{run: "r2"})
      assert Facade.dispatch(:cancel_tests, %{run: "r1"}) == {:ok, 1}

      assert Enum.reverse(RecordingClient.calls()) == [
               {:run_tests, "FooTest", "r1"},
               {:load_tests, "r2"},
               {:cancel_tests, "r1"}
             ]
    end

    test "the runs of the workspace: an Observer sees them, the Owner starts them" do
      observer = %{role: :observer}
      start = %{run: "r1", of: ["FooTest"], program: "own"}
      assert {:ok, _} = Facade.dispatch(:start_tests, start)
      assert {:ok, _} = Facade.dispatch(:start_tests, %{start | of: nil, program: "running"})
      assert Facade.dispatch(:start_tests, start, observer) == {:error, :unauthorized}
      assert {:ok, _} = Facade.dispatch(:test_run, %{number: 1, wait: 500}, observer)
      assert {:ok, []} = Facade.dispatch(:test_runs, %{}, observer)
      assert :ok = Facade.dispatch(:subscribe_test_runs, %{pid: self()}, observer)

      assert Enum.reverse(RecordingClient.calls()) == [
               {:start_tests, "r1", ["FooTest"], "own"},
               {:start_tests, "r1", nil, "running"},
               {:test_run, 1, 500},
               {:test_runs},
               {:subscribe_test_runs, self()}
             ]

      for bad <- [%{run: ""}, %{of: "FooTest"}, %{of: [1]}, %{program: "other"}] do
        assert Facade.dispatch(:start_tests, Map.merge(start, bad)) == {:error, :invalid_params}
      end

      assert Facade.dispatch(:start_tests, %{}) == {:error, :invalid_params}
      assert Facade.dispatch(:test_run, %{number: 1, wait: -1}) == {:error, :invalid_params}
    end

    test "a bad run id is invalid params, with no dist call" do
      for bad <- ["", 42, :r1] do
        assert Facade.dispatch(:run_tests, %{class: nil, run: bad}) == {:error, :invalid_params}
        assert Facade.dispatch(:load_tests, %{run: bad}) == {:error, :invalid_params}
        assert Facade.dispatch(:cancel_tests, %{run: bad}) == {:error, :invalid_params}
      end

      assert Facade.dispatch(:cancel_tests, %{}) == {:error, :invalid_params}
      assert RecordingClient.calls() == []
    end

    test "the observer role may NOT stop a run (change capability)" do
      assert Facade.dispatch(:cancel_tests, %{run: "r1"}, %{role: :observer}) ==
               {:error, :unauthorized}

      assert RecordingClient.calls() == []
    end
  end

  describe "ChangeLog author (BT-5728)" do
    # Every facade op that records a ChangeLog entry under an author: those whose
    # wire ops (`wire_ops/1`) include one of the workspace ops below. The facade
    # ops are found from `wire_ops/1`, but this list of authored wire ops is kept
    # by hand: a new authored wire op must be added here, and the "are exactly"
    # test below fails until it is, since its expected list pins the facade ops.
    @save_wire_ops [
      "save-method",
      "save-class",
      "save-class-comment",
      "remove-method",
      "remove-class",
      "rename-class",
      "rename-method"
    ]

    defp save_ops do
      Enum.filter(Facade.ops(), fn op ->
        case Facade.wire_ops(op) do
          wire when is_list(wire) -> Enum.any?(wire, &(&1 in @save_wire_ops))
          _ -> false
        end
      end)
    end

    defp save_params(:save), do: %{class: "C", selector: "m", source: "m => 1"}
    defp save_params(:new_class), do: %{source: "Object subclass: G", path: "src/g.bt"}
    defp save_params(:save_class_comment), do: %{class: "C", comment: "Counts."}
    defp save_params(:remove_method), do: %{class: "C", selector: "m"}
    defp save_params(:remove_class), do: %{class: "C"}
    defp save_params(:rename_class), do: %{class: "C", new_name: "D"}
    defp save_params(:rename_method), do: %{class: "C", selector: "m", new_selector: "n"}

    defp recorded_author do
      [call] = RecordingClient.calls()
      elem(call, tuple_size(call) - 1)
    end

    test "the authored ops are exactly the saves, removals and renames" do
      assert Enum.sort(save_ops()) ==
               [
                 :new_class,
                 :remove_class,
                 :remove_method,
                 :rename_class,
                 :rename_method,
                 :save,
                 :save_class_comment
               ]
    end

    test "every authored op records the signed-in user, never an author from the browser" do
      for op <- save_ops() do
        Process.put(:facade_calls, [])
        user = %{"sub" => "u-123", "email" => "alice@example.com", "email_verified" => true}
        # A crafted event cannot name its own author: params are ignored for it.
        params = Map.merge(save_params(op), %{author: "mallory", author_kind: "agent"})

        Facade.dispatch(op, params, %{user: user, role: :owner})
        assert recorded_author() == "liveview:alice@example.com", "op #{op}"
      end
    end

    test "every authored op falls back to liveview without a signed-in user" do
      for op <- save_ops() do
        Process.put(:facade_calls, [])
        Facade.dispatch(op, save_params(op))
        assert recorded_author() == "liveview", "op #{op}"
      end
    end
  end

  describe "structural refactors (BT-5728)" do
    test "remove/rename route to their own client call with the names as values" do
      assert Facade.dispatch(:remove_method, %{class: "Counter", selector: "inc"}) == {:ok, []}

      assert Facade.dispatch(:remove_method, %{class: "Counter", selector: "make", side: "class"}) ==
               {:ok, []}

      assert Facade.dispatch(:remove_class, %{class: "Counter"}) == {:ok, []}
      assert Facade.dispatch(:rename_class, %{class: "Counter", new_name: "Acc"}) == {:ok, []}

      assert Facade.dispatch(:rename_method, %{class: "C", selector: "a", new_selector: "b c"}) ==
               {:ok, []}

      assert RecordingClient.calls() |> Enum.reverse() == [
               {:remove_method, "Counter", "inc", "instance", "liveview"},
               {:remove_method, "Counter", "make", "class", "liveview"},
               {:remove_class, "Counter", "liveview"},
               {:rename_class, "Counter", "Acc", "liveview"},
               {:rename_method, "C", "a", "b c", "instance", "liveview"}
             ]
    end

    test "a bad side or a non-binary name is invalid params, with no dist call" do
      assert Facade.dispatch(:remove_method, %{class: "C", selector: "a", side: "meta"}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:rename_class, %{class: "C", new_name: :D}) ==
               {:error, :invalid_params}

      assert Facade.dispatch(:rename_method, %{class: "C", selector: "a", new_selector: 1}) ==
               {:error, :invalid_params}

      # A missing name is a bad request, not an unsupported op.
      assert Facade.dispatch(:remove_method, %{class: "C"}) == {:error, :invalid_params}
      assert Facade.dispatch(:rename_class, %{class: "C"}) == {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role is denied every refactor (change), with no dist call" do
      observer = %{role: :observer}

      assert Facade.dispatch(:remove_method, %{class: "C", selector: "a"}, observer) ==
               {:error, :unauthorized}

      assert Facade.dispatch(:remove_class, %{class: "C"}, observer) == {:error, :unauthorized}

      assert Facade.dispatch(:rename_class, %{class: "C", new_name: "D"}, observer) ==
               {:error, :unauthorized}

      assert Facade.dispatch(
               :rename_method,
               %{class: "C", selector: "a", new_selector: "b"},
               observer
             ) == {:error, :unauthorized}

      assert RecordingClient.calls() == []
    end
  end

  describe "New File + ChangeLog revert (ADR 0082 Phase 5, BT-2293)" do
    test "new_class/revert route to the client and pass their args through" do
      assert Facade.dispatch(:new_class, %{source: "Object subclass: G", path: "src/g.bt"}) ==
               {:ok, "src/g.bt"}

      assert Facade.dispatch(:revert, %{class: "Counter", selector: "value"}) ==
               {:ok, "Counter", [7]}

      assert {:new_class, "Object subclass: G", "src/g.bt", "liveview"} in RecordingClient.calls()
      # No `side` key in params — the client sees `nil` (the old side-agnostic
      # behavior), not a crash / missing arg.
      assert {:revert, "Counter", "value", nil} in RecordingClient.calls()
    end

    test "revert threads a `side` param through to the client (ADR 0112, BT-3187)" do
      assert Facade.dispatch(:revert, %{class: "Counter", selector: "foo", side: "instance"}) ==
               {:ok, "Counter", [7]}

      assert {:revert, "Counter", "foo", "instance"} in RecordingClient.calls()
    end

    for {op, answer} <- [
          revert_entries: {:ok, 2, [], [4, 7]},
          put_back_entries: {:ok, 2, []}
        ] do
      test "#{op} takes a list of numbers, from an owner" do
        op = unquote(op)
        assert Facade.capability(op) == :change
        assert Facade.dispatch(op, %{seqs: [4, 7]}) == unquote(Macro.escape(answer))
        assert RecordingClient.calls() == [{op, [4, 7]}]

        for bad <- [[], ["4"], nil],
            do: assert(Facade.dispatch(op, %{seqs: bad}) == {:error, :invalid_params})

        assert Facade.dispatch(op, %{seqs: [4]}, %{role: :observer}) == {:error, :unauthorized}
      end
    end

    test "non-binary args are invalid params, with no dist call" do
      assert Facade.dispatch(:new_class, %{source: "x", path: 42}) == {:error, :invalid_params}

      assert Facade.dispatch(:revert, %{class: "Counter", selector: :value}) ==
               {:error, :invalid_params}

      assert RecordingClient.calls() == []
    end

    test "the observer role is denied new_class/revert (change capability), with no dist call" do
      observer = %{role: :observer}

      assert Facade.dispatch(:new_class, %{source: "x", path: "src/g.bt"}, observer) ==
               {:error, :unauthorized}

      assert Facade.dispatch(:revert, %{class: "Counter", selector: "value"}, observer) ==
               {:error, :unauthorized}

      assert RecordingClient.calls() == []
    end
  end
end
