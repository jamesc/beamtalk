# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.WorkspaceRpcTest do
  @moduledoc """
  Direct unit tests for `BtAttach.Workspace`'s RPC-backed public functions
  (BT-3292), covering the branches `workspace_test.exs`'s "against an
  unreachable workspace" pattern cannot reach: a real disconnected node only
  ever produces `{:badrpc, :nodedown}`, so the success / non-badrpc-error /
  unexpected-reply arms of every `case rpc(...)` in the module go untested
  without a way to script what a "workspace" replies.

  `BtAttach.Workspace.rpc/4` is a thin wrapper over `:erpc.call/5`, so these
  tests stub that one call with `:meck` (already used for exactly this kind of
  branch-shaping in `workspace_classify_unreachable_hostname_test.exs`) rather
  than standing up a real distributed peer node — booting `:net_kernel`
  dynamically is not reliable across CI containers (see that file's moduledoc).
  `mock_rpc/1` maps `{module, function}` to a canned reply (or a 1-arity
  function of the call's `args`, for a handler that must branch on its input),
  so each test scripts exactly the reply sequence the function under test
  makes and nothing else — an unscripted call fails loudly via `flunk/1`
  rather than silently falling through to a real (and here, meaningless)
  network round-trip. Every scripted `{:badrpc, _}` reply below uses the
  `:mock_scripted` reason, deliberately distinct from the `:nodedown` a real
  disconnected `:erpc.call/5` produces — a test asserting on `:mock_scripted`
  can only pass if `mock_rpc/1` actually intercepted the call, so it can't
  silently degrade into re-testing `workspace_test.exs`'s unreachable-node
  path if the mock is ever deleted or mis-keyed.

  `async: false`: `:meck` globally replaces the `:erpc` module for the whole
  VM. ExUnit runs every `async: true` module (including `workspace_test.exs`'s
  real-disconnected-node tests, which also call through `:erpc.call/5`) to
  completion before any `async: false` module starts, so there is no
  interleaving with this file's global patch — the same assumption
  `workspace_classify_unreachable_hostname_test.exs` documents for `:net_adm`.

  One residual hazard the module boundary doesn't cover: `BtAttach.SessionRegistry`
  is a long-lived singleton (part of the app's supervision tree, not restarted
  per test) that arms a `session_reap_after_ms` (300ms in `config/test.exs`)
  timer per registered session and, on expiry, `spawn`s a **detached** process
  that calls the real `Workspace.close_session/1` — bypassing the injectable
  `:workspace_client` other suites stub. If an earlier `async: true` LiveView
  test's reap timer is still pending when this file's global mock is active,
  that detached process's `:erpc.call/5` lands here too. `@safe_defaults` below
  scripts a harmless reply for that one call so a stray reap can't `flunk/1`
  from a foreign, untracked process (which wouldn't fail the test that
  triggered it anyway — `flunk/1` only fails the test *process* it runs in —
  but would otherwise crash-log the unrelated detached process).
  """
  use ExUnit.Case, async: false

  alias BtAttach.Agent.Operation
  alias BtAttach.Workspace

  # See the moduledoc's "residual hazard" note: a stray SessionRegistry reap
  # firing while this file's global `:erpc` mock is active must not encounter
  # an unscripted call. Merged under every `mock_rpc/1` call's own handlers so
  # a test can override it, though none need to.
  # The reap's close is the dispatched `close` operation (BT-5199), one
  # `beamtalk_repl_ops:request/3` call (BT-5201).
  @safe_defaults %{
    {:beamtalk_repl_ops, :request} => {:status, :ok}
  }

  setup do
    :meck.new(:erpc, [:unstick, :passthrough])
    on_exit(fn -> :meck.unload() end)
    :ok
  end

  # Script `:erpc.call/5`'s reply for each `{module, function}` pair the
  # function under test is expected to hit. A value is returned verbatim on
  # EVERY call to that pair (there is no sequencing — two different calls to
  # the same pair get the same scripted reply); a 1-arity function is invoked
  # with the call's `args` list instead, so a handler can branch on the
  # request payload (e.g. `beamtalk_repl_ops:request/3`'s first arg is the op
  # name) when a test needs two distinct replies from the same pair. A call to
  # a pair with no handler (beyond `@safe_defaults`) fails the test
  # immediately instead of falling through to a real (here meaningless)
  # network round-trip.
  defp mock_rpc(handlers) when is_map(handlers) do
    handlers = Map.merge(@safe_defaults, handlers)

    :meck.expect(:erpc, :call, fn _node, mod, fun, args, _timeout ->
      case Map.fetch(handlers, {mod, fun}) do
        {:ok, response} when is_function(response, 1) ->
          response.(args)

        {:ok, response} ->
          response

        :error ->
          flunk("unscripted rpc call: #{mod}:#{fun}/#{length(args)} args=#{inspect(args)}")
      end
    end)
  end

  # Every dispatch_* helper is ONE `beamtalk_repl_ops:request/3` call (BT-5201),
  # so a test scripts just that call's reply (the first argument is the call
  # site's spelling of "the op-layer call").
  defp decode_ok({:beamtalk_repl_ops, :request}, reply),
    do: %{{:beamtalk_repl_ops, :request} => reply}

  # Like `decode_ok/2`, but for a wrapper whose behavior IS the request it
  # builds (which op name, which params) — `assertion` runs against the
  # request the workspace node receives (`"op"` merged into the flat params),
  # so a wrapper that sent the wrong op or dropped a param fails here rather
  # than only being provable by reading the source.
  defp decode_asserting(assertion, dispatch_reply) when is_function(assertion, 1) do
    %{
      {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
        assertion.(Map.put(params, "op", op))
        dispatch_reply
      end
    }
  end

  describe "the supervision tree (BT-5825)" do
    test "it says when its list was cut" do
      rows = [%{"pid" => "<0.1.0>"}]

      for {reply, answer} <- [
            {%{"nodes" => rows}, {:ok, rows, false}},
            {%{"nodes" => rows, "truncated" => true}, {:ok, rows, true}}
          ] do
        mock_rpc(decode_asserting(&assert(%{"op" => "process-tree"} = &1), {:value, reply}))
        assert Workspace.supervision_tree() == answer
      end
    end

    test "an error is passed on, and a reply of another shape is one" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, []}))
      assert Workspace.supervision_tree() == {:error, {:unexpected_reply, {:value, []}}}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :nope}))
      assert {:error, _} = Workspace.supervision_tree()
    end
  end

  describe "save_method/5 ChangeLog warnings (BT-5206)" do
    test "a clean save is {:ok, class}" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"class" => "Counter"}}))

      assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview") ==
               {:ok, "Counter"}
    end

    test "a save whose ChangeLog entry was not recorded carries the warnings" do
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{"class" => "Counter", "warnings" => ["ChangeLog append failed"]}}
        )
      )

      assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview") ==
               {:ok, "Counter", ["ChangeLog append failed"]}
    end

    test "what lint finds comes after the warnings, marked as lint (BT-7491)" do
      reply = %{"class" => "Counter", "path" => "src/c.bt", "lints" => ["Lint, line 2: x"]}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, reply}))

      assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview") ==
               {:ok, "Counter", [%{lint: "Lint, line 2: x"}]}

      assert Workspace.new_class("Object subclass: C", "src/c.bt", "liveview") ==
               {:ok, "src/c.bt", [%{lint: "Lint, line 2: x"}]}

      assert Workspace.save_class_comment("Counter", "Counts.", nil, "liveview") ==
               {:ok, "Counter", [%{lint: "Lint, line 2: x"}]}

      mock_rpc(
        decode_ok({:beamtalk_repl_ops, :request}, {:value, Map.put(reply, "warnings", ["w"])})
      )

      assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview") ==
               {:ok, "Counter", ["w", %{lint: "Lint, line 2: x"}]}
    end

    test "an empty warnings list is a clean save" do
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{"class" => "Counter", "warnings" => []}}
        )
      )

      assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview") ==
               {:ok, "Counter"}
    end
  end

  describe "format_flush_conflicts/1 (BT-5206)" do
    test "lists each conflicted file and reason, string or atom keys" do
      assert Workspace.format_flush_conflicts(%{
               "conflicts" => [%{"file" => "src/a.bt", "reason" => "external_edit"}]
             }) == "Flush found 1 conflict(s); not written: src/a.bt (external_edit)"

      assert Workspace.format_flush_conflicts(%{
               conflicts: [
                 %{file: "a.bt", reason: :target_exists},
                 %{file: "b.bt", reason: "external_edit"}
               ]
             }) ==
               "Flush found 2 conflict(s); not written: a.bt (target_exists); b.bt (external_edit)"
    end

    test "a file that was written, but not completely, is said with its detail" do
      detail = "the class was written, but old.bt was not deleted"

      assert Workspace.format_flush_conflicts(%{
               conflicts: [
                 %{file: "new.bt", reason: "old_file_kept", detail: detail},
                 %{file: "b.bt", reason: "external_edit"}
               ]
             }) ==
               "Flush found 2 conflict(s); not written: b.bt (external_edit); new.bt: " <> detail

      assert Workspace.format_flush_conflicts(%{
               "conflicts" => [
                 %{"file" => "new.bt", "reason" => "old_file_kept", "detail" => detail}
               ]
             }) == "Flush found 1 conflict(s); new.bt: " <> detail
    end

    test "no conflicts, or no summary, is nil" do
      assert Workspace.format_flush_conflicts(%{"conflicts" => []}) == nil
      assert Workspace.format_flush_conflicts(%{}) == nil
      assert Workspace.format_flush_conflicts(:odd) == nil
    end
  end

  describe "unsubscribe_all/1 (BT-5206)" do
    test "asks the subscription facade to drop the pid from every stream" do
      pid = self()

      mock_rpc(%{
        {:beamtalk_repl_subscriptions, :unsubscribe_all} => fn [^pid] -> :ok end
      })

      assert Workspace.unsubscribe_all(pid) == :ok
    end

    test "a dead workspace is a badrpc, never a crash (a LiveView terminates through it)" do
      mock_rpc(%{{:beamtalk_repl_subscriptions, :unsubscribe_all} => {:badrpc, :mock_scripted}})
      assert Workspace.unsubscribe_all(self()) == {:badrpc, :mock_scripted}
    end
  end

  describe "lend/2 — live terms for the agent (BT-7371)" do
    test "lends all of them, or says why not" do
      pairs = [{"asked_k7q2m9x4ab01", 3}]
      test = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :lend} => fn args ->
          send(test, args)
          :ok
        end
      })

      assert Workspace.lend(self(), pairs) == :ok
      assert_received [^test, ^pairs]

      error = {:beamtalk_error, :not_lent, :REPL, :undefined, "No.", :undefined, %{}}
      mock_rpc(%{{:beamtalk_repl_ops, :lend} => {:error, error}})
      assert Workspace.lend(self(), pairs) == {:error, error}
    end

    test "never passes on what a failed call came with: it can have the terms in it" do
      stack = [{:beamtalk_repl_ops, :lend, [self(), [{"asked_k7q2m9x4ab01", "s3cret"}]], []}]

      for {reply, reason} <- [
            {{:badrpc, {:EXIT, {:undef, stack}}}, :workspace_too_old},
            {{:badrpc, {:EXIT, {:badarg, stack}}}, :noconnection},
            {{:badrpc, :timeout}, :timeout},
            {{:badrpc, :nodedown}, :noconnection},
            {{:odd, stack}, :noconnection}
          ] do
        mock_rpc(%{{:beamtalk_repl_ops, :lend} => reply})
        assert Workspace.lend(self(), []) == {:error, reason}
      end
    end
  end

  describe "the kept runs (BT-7376)" do
    test "each has a call of its own" do
      test = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :keep_run} => fn args -> send(test, args) && :ok end,
        {:beamtalk_repl_ops, :kept_runs} => {:ok, ["one"]},
        {:beamtalk_repl_ops, :forget_runs} => fn args -> send(test, args) && :ok end
      })

      assert Workspace.keep_run("sealed") == :ok
      assert_received ["sealed"]
      assert Workspace.kept_runs() == {:ok, ["one"]}
      assert Workspace.forget_runs() == :ok
      assert_received []
    end

    test "a workspace without them, or none, is an error in each" do
      for {reply, reason} <- [
            {{:badrpc, {:EXIT, {:undef, []}}}, :workspace_too_old},
            {{:badrpc, :nodedown}, :noconnection},
            {{:ok, :odd}, :noconnection},
            {{:error, :no}, :no}
          ] do
        mock_rpc(%{
          {:beamtalk_repl_ops, :keep_run} => reply,
          {:beamtalk_repl_ops, :kept_runs} => reply,
          {:beamtalk_repl_ops, :forget_runs} => reply
        })

        assert Workspace.keep_run("sealed") == {:error, reason}
        assert Workspace.kept_runs() == {:error, reason}
        assert Workspace.forget_runs() == {:error, reason}
      end
    end
  end

  describe "start_session/1,2 — session creation (all rpc branches)" do
    test "start_session/2 returns the remote session pid on success" do
      pid = self()
      mock_rpc(%{{:beamtalk_repl_ops, :start_session} => {:ok, pid}})
      assert Workspace.start_session("sess-1", %{kind: "liveview"}) == pid
    end

    test "start_session/1 delegates to start_session/2 with a liveview meta" do
      pid = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :start_session} => fn ["sess-1", %{kind: "liveview"}] ->
          {:ok, pid}
        end
      })

      assert Workspace.start_session("sess-1") == pid
    end

    test "start_session/2 surfaces a badrpc as an unreachable error" do
      mock_rpc(%{{:beamtalk_repl_ops, :start_session} => {:badrpc, :mock_scripted}})

      assert Workspace.start_session("sess-1", %{}) ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "start_session/2 passes a structured error through, wrapped once (BT-5728)" do
      err =
        {:beamtalk_error, :session_limit, :REPL, :undefined,
         {:beamtalk_string, "Too many sessions"}, :undefined, %{}}

      mock_rpc(%{{:beamtalk_repl_ops, :start_session} => {:error, err}})
      assert Workspace.start_session("sess-1", %{}) == {:error, err}
    end

    test "start_session/2 names an off-contract reply as unexpected" do
      mock_rpc(%{{:beamtalk_repl_ops, :start_session} => :surprise})

      assert Workspace.start_session("sess-1", %{}) ==
               {:error, {:unexpected_reply, :surprise}}
    end
  end

  describe "attach_session/2 — through the shared session API (BT-5202)" do
    test "calls beamtalk_repl_ops:attach_session and keeps ok / gone / timeout apart" do
      pid = self()

      for {reply, expected} <- [ok: :ok, gone: {:error, :gone}, timeout: {:error, :timeout}] do
        mock_rpc(%{{:beamtalk_repl_ops, :attach_session} => fn [^pid, ^pid] -> reply end})
        assert Workspace.attach_session(pid, pid) == expected
      end
    end

    test "a badrpc is unreachable; any other reply is unexpected" do
      mock_rpc(%{{:beamtalk_repl_ops, :attach_session} => {:badrpc, :mock_scripted}})
      assert Workspace.attach_session(self(), self()) == {:error, {:unreachable, :mock_scripted}}

      mock_rpc(%{{:beamtalk_repl_ops, :attach_session} => :odd})
      assert Workspace.attach_session(self(), self()) == {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "interrupt/1 — through the interrupt operation (BT-5202)" do
    test "dispatches `interrupt` with the session pid and answers :ok" do
      pid = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn ["interrupt", %{}, ^pid] -> {:status, :ok} end
      })

      assert Workspace.interrupt(pid) == :ok
    end

    test "surfaces a structured error, a badrpc and an odd reply" do
      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, :boom}})
      assert Workspace.interrupt(self()) == {:error, :boom}

      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:badrpc, :mock_scripted}})
      assert Workspace.interrupt(self()) == {:error, {:unreachable, :mock_scripted}}

      mock_rpc(%{{:beamtalk_repl_ops, :request} => :odd})
      assert Workspace.interrupt(self()) == {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "session_alive?/1 (the session API, BT-5202)" do
    test "session_alive?/1 returns the boolean the workspace reports for that pid" do
      pid = self()
      mock_rpc(%{{:beamtalk_repl_ops, :session_alive} => fn [^pid] -> true end})
      assert Workspace.session_alive?(pid) == true

      mock_rpc(%{{:beamtalk_repl_ops, :session_alive} => false})
      assert Workspace.session_alive?(pid) == false
    end

    test "session_alive?/1 treats a badrpc as not-alive" do
      mock_rpc(%{{:beamtalk_repl_ops, :session_alive} => {:badrpc, :mock_scripted}})
      assert Workspace.session_alive?(self()) == false
    end
  end

  describe "eval/2 — term-returning eval seam (BT-2399)" do
    test "success returns the live term with stringified output/warnings" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:ok, 42, ~c"output", [:warn1]}))

      assert Workspace.eval(self(), "1 + 1") ==
               {:ok, 42, "output", [%{message: "warn1", hint: nil}]}
    end

    test "a compiler warning keeps its hint as its own field (BT-4449)" do
      warnings = [
        %{
          message: "Udp class does not conform to Transport class",
          hint: "missing: class defaultPort"
        },
        %{message: "no hint here"}
      ]

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:ok, 1, ~c"", warnings}))

      assert Workspace.eval(self(), "x") ==
               {:ok, 1, "",
                [
                  %{
                    message: "Udp class does not conform to Transport class",
                    hint: "missing: class defaultPort"
                  },
                  %{message: "no hint here", hint: nil}
                ]}
    end

    test "an error result carries stringified output/warnings alongside the reason" do
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:error, {:beamtalk_error, :boom}, ~c"partial", []}
        )
      )

      assert Workspace.eval(self(), "boom") ==
               {:error, {:beamtalk_error, :boom}, "partial", []}
    end

    test "a bare 2-tuple error (decode failure) degrades to empty output/warnings" do
      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, :bad_json}})
      assert Workspace.eval(self(), "bad") == {:error, :bad_json, "", []}
    end

    test "a badrpc is reported as unreachable" do
      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:badrpc, :mock_scripted}})
      assert Workspace.eval(self(), "x") == {:error, {:unreachable, :mock_scripted}, "", []}
    end

    test "an unrecognised reply degrades to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :something_weird))

      assert Workspace.eval(self(), "x") ==
               {:error, {:unexpected_reply, :something_weird}, "", []}
    end
  end

  describe "structural refactors (BT-5728)" do
    test "remove_method sends remove-method with the names and side as params" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert decoded == %{
                     "op" => "remove-method",
                     "class" => "Counter",
                     "selector" => "at:put:",
                     "side" => "class",
                     "author" => "liveview",
                     "author_kind" => "human"
                   }
          end,
          {:value, %{"class" => "Counter"}}
        )
      )

      assert Workspace.remove_method("Counter", "at:put:", "class", "liveview") == {:ok, []}
    end

    test "remove_class, rename_class and rename_method send their ops" do
      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
          case op do
            "remove-class" ->
              assert %{"class" => "Counter"} = params

            "rename-class" ->
              assert %{"class" => "Counter", "new_name" => "Acc"} = params

            "rename-method" ->
              assert %{
                       "class" => "Counter",
                       "selector" => "a",
                       "new_selector" => "b",
                       "side" => "instance"
                     } = params
          end

          {:value, %{"warnings" => ["not recorded"]}}
        end
      })

      assert Workspace.remove_class("Counter", "liveview") == {:ok, ["not recorded"]}
      assert Workspace.rename_class("Counter", "Acc", "liveview") == {:ok, ["not recorded"]}

      assert Workspace.rename_method("Counter", "a", "b", "instance", "liveview") ==
               {:ok, ["not recorded"]}
    end

    test "each refactor op sends the author it is given, kind human" do
      me = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
          send(me, {:sent, op, params["author"], params["author_kind"]})
          {:value, %{}}
        end
      })

      author = "liveview:alice@example.com"
      assert Workspace.remove_method("C", "m", "instance", author) == {:ok, []}
      assert Workspace.remove_class("C", author) == {:ok, []}
      assert Workspace.rename_class("C", "D", author) == {:ok, []}
      assert Workspace.rename_method("C", "m", "n", "instance", author) == {:ok, []}

      for op <- ["remove-method", "remove-class", "rename-class", "rename-method"] do
        assert_received {:sent, ^op, ^author, "human"}
      end
    end

    test "a structured refusal is the error" do
      err = {:beamtalk_error, :selector_not_found}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))
      assert Workspace.remove_method("Counter", "nope", "instance", "liveview") == {:error, err}
    end
  end

  describe "browse-surface dispatch_browse branch matrix (via browse_classes)" do
    test "a {:value, _} dispatch reply is returned verbatim" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, [%{"name" => "Counter"}]}))
      assert Workspace.browse_classes() == {:value, [%{"name" => "Counter"}]}
    end

    test "a {:error, _} dispatch reply is returned verbatim" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :unknown_class}))
      assert Workspace.browse_classes() == {:error, :unknown_class}
    end

    test "an unrecognised dispatch reply degrades to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.browse_classes() == {:error, {:unexpected_reply, :odd}}
    end

    test "a {:badrpc, _} reply from the request call is unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.browse_classes() == {:error, {:unreachable, :mock_scripted}}
    end
  end

  describe "browse-surface one-off wrappers (BT-2488/BT-2578/BT-2648/BT-2903/BT-3238)" do
    test "browse_categories dispatches browse-categories with the class param" do
      mock_rpc(
        decode_asserting(
          fn decoded -> assert %{"op" => "browse-categories", "class" => "Counter"} = decoded end,
          {:value, %{"categories" => []}}
        )
      )

      assert Workspace.browse_categories("Counter") == {:value, %{"categories" => []}}
    end

    test "browse_native_source/1 defaults selector to nil (the param is omitted)" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert %{"op" => "browse-native-source", "class" => "Counter"} = decoded
            refute Map.has_key?(decoded, "selector")
          end,
          {:value, %{"class" => "Counter"}}
        )
      )

      assert Workspace.browse_native_source("Counter") == {:value, %{"class" => "Counter"}}
    end

    test "browse_native_source/2 passes an explicit selector" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert %{
                     "op" => "browse-native-source",
                     "class" => "Counter",
                     "selector" => "foo"
                   } = decoded
          end,
          {:value, %{"selector" => "foo"}}
        )
      )

      assert Workspace.browse_native_source("Counter", "foo") == {:value, %{"selector" => "foo"}}
    end

    test "browse_native_module_source dispatches with a module param (no class)" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert %{"op" => "browse-native-source", "module" => "lists"} = decoded
            refute Map.has_key?(decoded, "class")
          end,
          {:value, %{"module" => "lists"}}
        )
      )

      assert Workspace.browse_native_module_source("lists") == {:value, %{"module" => "lists"}}
    end

    test "browse_native_modules dispatches browse-native-modules" do
      mock_rpc(
        decode_asserting(
          fn decoded -> assert %{"op" => "browse-native-modules"} = decoded end,
          {:value, []}
        )
      )

      assert Workspace.browse_native_modules() == {:value, []}
    end

    test "project_text dispatches project-text, and says when the reply is none" do
      asks = fn decoded ->
        assert decoded == %{"op" => "project-text", "name" => "README.md"}
      end

      reply = %{"name" => "README.md", "text" => "# Bank", "truncated" => true}
      mock_rpc(decode_asserting(asks, {:value, reply}))
      assert Workspace.project_text("README.md") == {:ok, %{text: "# Bank", truncated: true}}

      mock_rpc(decode_asserting(asks, {:value, []}))
      assert Workspace.project_text("README.md") == {:error, {:unexpected_reply, {:value, []}}}
    end

    test "package_readme dispatches package-readme" do
      asks = fn decoded ->
        assert decoded == %{"op" => "package-readme", "package" => "http"}
      end

      reply = &{:value, %{"package" => "http", "text" => &1, "truncated" => &2}}
      mock_rpc(decode_asserting(asks, reply.("# HTTP", true)))
      assert Workspace.package_readme("http") == {:ok, %{text: "# HTTP", truncated: true}}

      mock_rpc(decode_asserting(asks, reply.(:null, false)))
      assert Workspace.package_readme("http") == {:ok, nil}

      mock_rpc(decode_asserting(asks, {:value, []}))
      assert Workspace.package_readme("http") == {:error, {:unexpected_reply, {:value, []}}}
    end

    test "packages dispatches packages, and says when the reply is none" do
      asks = fn decoded -> assert %{"op" => "packages"} = decoded end
      mock_rpc(decode_asserting(asks, {:value, %{"packages" => [%{"name" => "http"}]}}))
      assert Workspace.packages() == {:ok, [%{"name" => "http"}]}

      mock_rpc(decode_asserting(asks, {:value, []}))
      assert Workspace.packages() == {:error, {:unexpected_reply, {:value, []}}}
    end

    test "browse_type_aliases dispatches browse-type-aliases" do
      mock_rpc(
        decode_asserting(
          fn decoded -> assert %{"op" => "browse-type-aliases"} = decoded end,
          {:value, []}
        )
      )

      assert Workspace.browse_type_aliases() == {:value, []}
    end

    test "browse_alias_source/1 dispatches browse-alias-source with no package param" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert %{"op" => "browse-alias-source", "name" => "RestartStrategy"} = decoded
            refute Map.has_key?(decoded, "package")
          end,
          {:value, %{"name" => "RestartStrategy"}}
        )
      )

      assert Workspace.browse_alias_source("RestartStrategy") ==
               {:value, %{"name" => "RestartStrategy"}}
    end

    test "browse_alias_source/2 dispatches browse-alias-source with a package param" do
      mock_rpc(
        decode_asserting(
          fn decoded ->
            assert %{
                     "op" => "browse-alias-source",
                     "name" => "RestartStrategy",
                     "package" => "my_app"
                   } = decoded
          end,
          {:value, %{"name" => "RestartStrategy", "package" => "my_app"}}
        )
      )

      assert Workspace.browse_alias_source("RestartStrategy", "my_app") ==
               {:value, %{"name" => "RestartStrategy", "package" => "my_app"}}
    end
  end

  describe "completion-surface: complete/2, hover/2, diagnostics/1,2 (all branches)" do
    test "complete/2 returns stringified completion candidates" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:completions, [:foo, :bar]}))
      assert Workspace.complete(self(), "Coun") == {:ok, ["foo", "bar"]}
    end

    test "complete/2 propagates a dispatch error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :bad_receiver}))
      assert Workspace.complete(self(), "x") == {:error, :bad_receiver}
    end

    test "complete/2 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.complete(self(), "x") == {:error, {:unreachable, :mock_scripted}}
    end

    test "complete/2 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.complete(self(), "x") == {:error, {:unexpected_reply, :odd}}
    end

    test "hover/2 returns the formatted docs string" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:docs, "Counter class docs"}))
      assert Workspace.hover(self(), "Counter") == {:ok, "Counter class docs"}
    end

    test "keyword_selector_at/2 returns the live nav-query value (BT-4455)" do
      mock_rpc(
        decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"selector" => "fetch:options:"}})
      )

      assert Workspace.keyword_selector_at("Fetcher fetch:", %{suffix: " u options: o"}) ==
               {:value, %{"selector" => "fetch:options:"}}
    end

    test "keyword_selector_at/2 surfaces a badrpc as unreachable (BT-4455)" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.keyword_selector_at("X a:") == {:error, {:unreachable, :mock_scripted}}
    end

    test "hover/3 forwards the editor context and returns the docs (BT-4343)" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:docs, "fetch:options: docs"}))

      assert Workspace.hover(self(), "  options:", %{before: "Fetcher fetch: u\n", suffix: " o"}) ==
               {:ok, "fetch:options: docs"}
    end

    test "hover/3 sends the edited class and side only when both are given (BT-4463)" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request["class"] == "Counter"
            assert request["side"] == "class"
          end,
          {:docs, "docs"}
        )
      )

      assert Workspace.hover(self(), "self size", %{class: "Counter", side: "class"}) ==
               {:ok, "docs"}

      mock_rpc(
        decode_asserting(
          fn request ->
            refute Map.has_key?(request, "class")
            refute Map.has_key?(request, "side")
          end,
          {:docs, "docs"}
        )
      )

      assert Workspace.hover(self(), "self size", %{class: "Counter"}) == {:ok, "docs"}
    end

    test "hover/2 propagates a dispatch error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :unresolved}))
      assert Workspace.hover(self(), "x") == {:error, :unresolved}
    end

    test "hover/2 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.hover(self(), "x") == {:error, {:unreachable, :mock_scripted}}
    end

    test "hover/2 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.hover(self(), "x") == {:error, {:unexpected_reply, :odd}}
    end

    test "diagnostics/2 defaults mode to expression and normalizes each diagnostic" do
      diag = %{start: 0, end: 3, severity: :error, message: "bad token"}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:diagnostics, [diag]}))

      assert Workspace.diagnostics(self(), "1 +") ==
               {:ok, [%{"from" => 0, "to" => 3, "severity" => "error", "message" => "bad token"}]}
    end

    test "diagnostics/3 accepts an explicit mode and a non-map entry degrades gracefully" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:diagnostics, [:not_a_map]}))

      assert Workspace.diagnostics(self(), "body", "method") ==
               {:ok, [%{"from" => 0, "to" => 0, "severity" => "error", "message" => ""}]}
    end

    test "diagnostics/3 propagates a dispatch error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :parse_failed}))
      assert Workspace.diagnostics(self(), "x", "expression") == {:error, :parse_failed}
    end

    test "diagnostics/3 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.diagnostics(self(), "x", "expression") ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "diagnostics/3 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))

      assert Workspace.diagnostics(self(), "x", "expression") ==
               {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "close_session/1, kill_actor/1, actors/0, sessions/0 — wire ops (BT-5199)" do
    test "close_session/1 dispatches `close` with the session as its SessionPid" do
      session = spawn(fn -> :ok end)
      test = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn ["close", params, pid] ->
          assert params == %{}
          send(test, {:closed, pid})
          {:status, :ok}
        end
      })

      assert Workspace.close_session(session) == :ok
      assert_received {:closed, ^session}
    end

    test "close_session/1 surfaces a dispatch badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.close_session(self()) == {:error, {:unreachable, :mock_scripted}}
    end

    test "kill_actor/1 dispatches `kill` with the live pid, formatting nothing client-side" do
      pid = self()

      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "kill", "actor" => pid} end,
          {:status, :ok}
        )
      )

      assert Workspace.kill_actor({:beamtalk_object, :Counter, :counter, pid}) == :ok
    end

    test "kill_actor/1 passes a refusal through and rejects a non-actor term" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :system_actor}))

      assert Workspace.kill_actor({:beamtalk_object, :T, :t, self()}) == {:error, :system_actor}
      assert Workspace.kill_actor(42) == {:error, :not_inspectable}
    end

    test "kill_actor/1 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.kill_actor({:beamtalk_object, :T, :t, self()}) ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "actors/0 unwraps its op term; the pid text comes from the op" do
      actor = %{pid: self(), class: :Counter, pid_text: "<0.77.0>"}

      mock_rpc(
        decode_ok({:beamtalk_repl_ops, :request}, fn
          ["actors", _, _] -> {:actors, [actor]}
        end)
      )

      assert Workspace.actors() == {:ok, [actor]}
    end

    test "actors/0 makes one operation call and no pid formatting call" do
      test_pid = self()

      :meck.expect(:erpc, :call, fn _node, mod, fun, args, _timeout ->
        send(test_pid, {:called, mod, fun, List.first(args)})
        {:actors, [%{pid: self(), pid_text: "<0.1.0>"}]}
      end)

      assert {:ok, [_]} = Workspace.actors()
      assert_received {:called, :beamtalk_repl_ops, :request, "actors"}
      refute_received {:called, _, _, _}
    end
  end

  describe "crashes/0 and subscribe_crashes/1 (BT-7386)" do
    test "the list comes as it is, and an older workspace has none" do
      mock_rpc(%{{:beamtalk_repl_ops, :crashes} => %{entries: [%{id: 1}], left_out: 0}})
      assert Workspace.crashes() == {:ok, [%{id: 1}]}

      mock_rpc(%{{:beamtalk_repl_ops, :crashes} => {:badrpc, {:EXIT, {:undef, []}}}})
      assert {:error, _} = Workspace.crashes()

      mock_rpc(%{{:beamtalk_repl_ops, :crashes} => {:error, :unavailable}})
      assert {:error, _} = Workspace.crashes()
    end

    test "the page's process is told of the next one" do
      me = self()
      mock_rpc(%{{:beamtalk_repl_subscriptions, :subscribe_crashes} => fn [^me] -> :ok end})
      assert Workspace.subscribe_crashes(me) == :ok
    end
  end

  describe "running/0 and running_system/0 (BT-7572)" do
    test "each scope is asked for, and an older workspace is told from a failure" do
      said = %{rows: [], actors: 0, memory: 0, look: [], most_memory: []}

      for {read, scope} <- [
            {&Workspace.running/0, :default},
            {&Workspace.running_system/0, :system}
          ] do
        mock_rpc(%{{:beamtalk_repl_ops, :running} => fn [^scope] -> said end})
        assert read.() == {:ok, said}
      end

      mock_rpc(%{{:beamtalk_repl_ops, :running} => {:badrpc, {:EXIT, {:undef, []}}}})
      assert Workspace.running() == {:error, :workspace_too_old}
      mock_rpc(%{{:beamtalk_repl_ops, :running} => {:badrpc, :timeout}})
      assert Workspace.running() == {:error, {:unreachable, :timeout}}
      mock_rpc(%{{:beamtalk_repl_ops, :running} => :nope})
      assert Workspace.running() == {:error, {:unexpected_reply, :nope}}
    end
  end

  describe "test-runner surface: run_tests/2, load_tests/1, cancel_tests/1 (BT-2557)" do
    test "run_tests(nil) runs test-all and normalizes the result, including a non-map entry" do
      result = %{
        total: 2,
        passed: 1,
        failed: 1,
        skipped: 0,
        duration: 12.5,
        tests: [
          %{name: :test_increment, class: :CounterTest, status: :pass},
          %{
            name: :test_decrement,
            class: :CounterTest,
            status: :fail,
            error: "expected 0, got 1"
          },
          :not_a_map
        ]
      }

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
          request = Map.put(params, "op", op)
          assert %{"op" => "test-all"} = request

          {:test_results, result}
        end
      })

      assert {:ok, normalized} = Workspace.run_tests(nil)
      assert normalized["total"] == 2
      assert normalized["passed"] == 1
      assert normalized["failed"] == 1
      assert normalized["duration"] == 12.5

      assert Enum.map(normalized["tests"], & &1["name"]) == [
               "test_increment",
               "test_decrement",
               inspect(:not_a_map)
             ]

      assert Enum.at(normalized["tests"], 1)["detail"] == "expected 0, got 1"
      assert Enum.at(normalized["tests"], 2)["status"] == "fail"
    end

    test "run_tests/1 with a class name runs a single-class test and stringifies a non-binary detail" do
      result = %{
        total: 1,
        passed: 0,
        failed: 0,
        skipped: 1,
        duration: 0.1,
        tests: [%{name: :test_x, class: :CounterTest, status: :skip, reason: {:disabled, :flaky}}]
      }

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
          request = Map.put(params, "op", op)
          assert %{"op" => "test", "class" => "CounterTest"} = request

          {:test_results, result}
        end
      })

      assert {:ok, normalized} = Workspace.run_tests("CounterTest")
      [entry] = normalized["tests"]
      assert entry["detail"] == inspect({:disabled, :flaky})
    end

    test "run_tests/1 propagates a dispatch error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :execute_denied}))
      assert Workspace.run_tests(nil) == {:error, :execute_denied}
    end

    test "run_tests/1 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.run_tests(nil) == {:error, {:unreachable, :mock_scripted}}
    end

    test "run_tests/1 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.run_tests(nil) == {:error, {:unexpected_reply, :odd}}
    end

    test "load_tests/0 returns the loaded classes on success" do
      mock_rpc(
        decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"classes" => ["CounterTest"]}})
      )

      assert Workspace.load_tests() == {:ok, %{"classes" => ["CounterTest"]}}
    end

    test "load_tests/0 degrades an unexpected value shape to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"nope" => true}}))
      assert Workspace.load_tests() == {:error, {:unexpected_reply, %{"nope" => true}}}
    end

    test "load_tests/0 propagates a dispatch error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :compile_failed}))
      assert Workspace.load_tests() == {:error, :compile_failed}
    end

    test "load_tests/0 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.load_tests() == {:error, {:unreachable, :mock_scripted}}
    end

    test "load_tests/0 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.load_tests() == {:error, {:unexpected_reply, :odd}}
    end

    # BT-5728: a run id rides each run/load as the `run` param, and Stop is the
    # `cancel-tests` op naming it.
    test "run_tests/2 and load_tests/1 send the run id as `run`" do
      test_pid = self()

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => fn [op, params, _session_pid] ->
          send(test_pid, {:sent, op, params})

          case op do
            "load-tests" when is_map_key(params, "background") -> {:value, %{"load" => params}}
            "load-tests" -> {:value, %{"classes" => []}}
            _ -> {:test_results, %{tests: []}}
          end
        end
      })

      assert {:ok, _} = Workspace.run_tests(nil, "r1")
      assert {:ok, _} = Workspace.run_tests("CounterTest", "r2")
      assert {:ok, _} = Workspace.load_tests("r3")
      assert {:ok, _} = Workspace.run_tests(nil)

      for {class, more} <- [{nil, %{}}, {"CounterTest", %{"class" => "CounterTest"}}] do
        sent = Map.merge(%{"run" => "r4", "background" => true}, more)
        assert Workspace.start_loading_tests("r4", class) == {:ok, sent}
      end

      assert_received {:sent, "test-all", %{"run" => "r1"}}
      assert_received {:sent, "test", %{"class" => "CounterTest", "run" => "r2"}}
      assert_received {:sent, "load-tests", %{"run" => "r3"}}
      assert_received {:sent, "test-all", params}
      refute Map.has_key?(params, "run")
    end

    test "what is not there in the test files or their load is nil, not `:null`" do
      row = %{"name" => "FooTest", "superclass" => :null}
      load = %{"run" => "r1", "of" => :null, "state" => "starting"}
      told = %{"state" => "ready", "classes" => [row], "load" => load}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, told}))

      assert {:value, %{"classes" => [%{"superclass" => nil}], "load" => %{"of" => nil}}} =
               Workspace.project_tests(%{"kind" => "classes"})

      assert {:ok, %{"of" => nil}} = Workspace.start_loading_tests("r1", nil)

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{told | "load" => :null}}))
      assert {:value, %{"load" => nil}} = Workspace.project_tests(%{"kind" => "load"})
    end

    test "cancel_tests/1 sends cancel-tests with the run id, on the short timeout" do
      test_pid = self()

      :meck.expect(:erpc, :call, fn _node, :beamtalk_repl_ops, :request, args, timeout ->
        send(test_pid, {:sent, args, timeout})
        {:value, %{"stopped" => 1}}
      end)

      assert Workspace.cancel_tests("r1") == {:ok, 1}
      assert_received {:sent, ["cancel-tests", %{"run" => "r1"}, _pid], timeout}
      # The interactive bound, not the 10-minute test-run one.
      assert timeout <= 5_000
    end

    test "cancel_tests/1 surfaces errors and unexpected replies" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :denied}))
      assert Workspace.cancel_tests("r1") == {:error, :denied}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.cancel_tests("r1") == {:error, {:unreachable, :mock_scripted}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.cancel_tests("r1") == {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "write-surface: save_method/5, new_class/3, revert/3, reload_file/1, flush/0" do
    test "save_method/5 dispatches save-method with structured params and returns the class" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{
                     "op" => "save-method",
                     "class" => "Counter",
                     "selector" => "at:put:",
                     "source" => "\"quoted\" {braces} \\ ^self",
                     "side" => "instance",
                     "author" => "liveview",
                     "author_kind" => "human"
                   }
          end,
          {:value, %{"class" => "Counter", "selector" => "at:put:"}}
        )
      )

      assert Workspace.save_method(
               "Counter",
               "at:put:",
               "\"quoted\" {braces} \\ ^self",
               "instance",
               "liveview"
             ) ==
               {:ok, "Counter"}
    end

    test "save_method/6 sends the version the edit started from, and none when not given" do
      for {base, sent} <- [{"0f1e", "0f1e"}, {nil, nil}] do
        mock_rpc(
          decode_asserting(
            fn request -> assert request["base_version"] == sent end,
            {:value, %{"class" => "Counter", "selector" => "inc", "version" => "2d3c"}}
          )
        )

        assert Workspace.save_method("Counter", "inc", "1", "instance", "liveview", base) ==
                 {:ok, "Counter"}
      end
    end

    test "save_method/5 sends a class-side save as side class (BT-5421)" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request["op"] == "save-method"
            assert request["side"] == "class"
            assert request["source"] == "class motto => 2"
          end,
          {:value, %{"class" => "Greeter", "selector" => "motto"}}
        )
      )

      assert Workspace.save_method("Greeter", "motto", "class motto => 2", "class", "liveview") ==
               {:ok, "Greeter"}
    end

    test "save_method/5 returns the operation's structured error as is" do
      err = {:beamtalk_error, :compile_failed}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))

      assert Workspace.save_method("Counter", "increment", "bad(", "instance", "liveview") ==
               {:error, err}
    end

    test "save_method/5 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.save_method("Counter", "increment", "^self", "instance", "liveview") ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "save_method/5 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))

      assert Workspace.save_method("Counter", "increment", "^self", "instance", "liveview") ==
               {:error, {:unexpected_reply, :odd}}
    end

    test "new_class/3 dispatches save-class and returns the target path" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{
                     "op" => "save-class",
                     "source" => "Object subclass: Greeter",
                     "path" => "src/greeter.bt",
                     "author" => "liveview",
                     "author_kind" => "human"
                   }
          end,
          {:value, %{"path" => "src/greeter.bt"}}
        )
      )

      assert Workspace.new_class("Object subclass: Greeter", "src/greeter.bt", "liveview") ==
               {:ok, "src/greeter.bt"}
    end

    test "save_class_comment/4 sends the text and the version it started from" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{
                     "op" => "save-class-comment",
                     "class" => "Counter",
                     "comment" => "Counts.",
                     "base_version" => "v1",
                     "author" => "liveview",
                     "author_kind" => "human"
                   }
          end,
          {:value, %{"class" => "Counter", "version" => "v2"}}
        )
      )

      assert Workspace.save_class_comment("Counter", "Counts.", "v1", "liveview") ==
               {:ok, "Counter"}
    end

    test "save_file/4 sends the text, and a version only when there is one" do
      for {version, sent} <- [{"v1", %{"base_version" => "v1"}}, {nil, %{}}] do
        mock_rpc(
          decode_asserting(
            fn request ->
              assert request ==
                       Map.merge(sent, %{
                         "op" => "save-file",
                         "path" => "README.md",
                         "text" => "Shop.",
                         "author" => "liveview",
                         "author_kind" => "human"
                       })
            end,
            {:value, %{"path" => "README.md", "version" => "v2", "unsaved" => true}}
          )
        )

        assert Workspace.save_file("README.md", "Shop.", version, "liveview") ==
                 {:ok, "README.md"}
      end
    end

    test "read_file/1 answers the text with its version" do
      reply = %{"path" => "README.md", "text" => "Shop.", "version" => "v1", "unsaved" => true}

      mock_rpc(
        decode_asserting(
          &assert(&1 == %{"op" => "read-file", "path" => "README.md"}),
          {:value, reply}
        )
      )

      assert Workspace.read_file("README.md") ==
               {:ok, %{path: "README.md", text: "Shop.", version: "v1", unsaved: true}}
    end

    test "save_method/5 and new_class/3 send the author they are given (BT-5728)" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request["author"] == "liveview:alice@example.com"
            assert request["author_kind"] == "human"
          end,
          {:value, %{"class" => "Counter", "path" => "src/c.bt"}}
        )
      )

      assert Workspace.save_method(
               "Counter",
               "inc",
               "1",
               "instance",
               "liveview:alice@example.com"
             ) ==
               {:ok, "Counter"}

      assert Workspace.new_class("Object subclass: C", "src/c.bt", "liveview:alice@example.com") ==
               {:ok, "src/c.bt"}
    end

    test "new_class/3 returns the ChangeLog warnings the operation reports" do
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{"path" => "src/g.bt", "warnings" => ["ChangeLog append failed"]}}
        )
      )

      assert Workspace.new_class("Object subclass: G", "src/g.bt", "liveview") ==
               {:ok, "src/g.bt", ["ChangeLog append failed"]}
    end

    test "new_class/3 returns the operation's structured error as is" do
      err = {:beamtalk_error, :name_clash}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))

      assert Workspace.new_class("Object subclass: Greeter", "src/greeter.bt", "liveview") ==
               {:error, err}
    end

    test "new_class/3 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.new_class("Object subclass: G", "src/g.bt", "liveview") ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "new_class/3 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))

      assert Workspace.new_class("Object subclass: G", "src/g.bt", "liveview") ==
               {:error, {:unexpected_reply, :odd}}
    end

    test "open_turn/3 and close_turn/1 say which question the agent works on" do
      me = self()

      mock_rpc(
        decode_asserting(
          fn request -> send(me, request) end,
          {:value, %{"turn" => "q1"}}
        )
      )

      assert Workspace.open_turn("k1", "q1", me) == :ok
      # The process as it is: the question ends with it.
      assert_received %{"op" => "agent-turn", "key" => "k1", "turn" => "q1", "owner" => ^me}
      assert Workspace.close_turn("k1") == :ok
      assert_received %{"op" => "agent-turn", "key" => "k1"} = request
      refute is_map_key(request, "turn")

      # A workspace of before does not know it.
      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, {:beamtalk_error, :unknown_op}}})
      assert {:error, _} = Workspace.open_turn("k1", "q1", me)
    end

    test "plan_save/1 names what a save would write, and permit/3 allows just that" do
      me = self()

      entry = fn over ->
        Map.merge(
          %{
            "epoch" => 1,
            "seq" => 1,
            "kind" => "instance",
            "class" => "Counter",
            "side" => "instance",
            "selector" => "up",
            "old_class" => :null,
            "old_selector" => :null,
            "files" => ["src/Counter.bt"],
            "turn" => "q1",
            "on_top_of" => [],
            "removes" => false
          },
          over
        )
      end

      entries = [
        entry.(%{"kind" => "class", "side" => "class"}),
        entry.(%{"kind" => "file", "files" => ["README.md"], "turn" => :null}),
        entry.(%{"kind" => "remove-method", "removes" => true, "on_top_of" => ["q0", :null]}),
        entry.(%{
          "kind" => "rename-class",
          "old_class" => "Old",
          "removes" => true,
          "files" => ["src/Old.bt", "src/Counter.bt", "src/uses.bt"]
        })
      ]

      skipped = [
        entry.(%{"kind" => "remove-class", "class" => "Gone", "files" => ["src/gone.bt"]})
        |> Map.put("reason", "destructive"),
        Map.put(entry.(%{}), "reason", "new class not flushed")
      ]

      plan = %{"entries" => entries, "skipped" => skipped}
      mock_rpc(decode_asserting(fn request -> send(me, request) end, {:value, plan}))

      assert {:ok, %{changes: changes, left: left}} =
               Workspace.plan_save(%{"file" => "README.md"})

      assert_received %{"op" => "plan-save", "file" => "README.md"}

      assert left == [
               %{
                 name: "Gone, removed with its file src/gone.bt",
                 reason: "a removal or a new name stays out of this save"
               },
               %{name: "Counter » up", reason: "new class not flushed"}
             ]

      assert Enum.map(changes, & &1.what) ==
               [
                 "Counter class » up",
                 "README.md",
                 "Counter » up, removed",
                 "Counter, until now Old, in src/Old.bt, src/Counter.bt, src/uses.bt"
               ]

      assert Enum.map(changes, & &1.turns) == [["q1"], [nil], ["q1", "q0", nil], ["q1"]]

      mock_rpc(
        decode_asserting(fn request -> send(me, request) end, {:value, %{"kind" => "save"}})
      )

      assert Workspace.permit("k1", "q1", {:save, %{"entries" => [[1, 1]]}}) == :ok

      assert_received %{
        "op" => "agent-permit",
        "key" => "k1",
        "turn" => "q1",
        "kind" => "save",
        "operation" => %{"entries" => [[1, 1]]}
      }

      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, :closed}})
      assert {:error, _} = Workspace.permit("k1", "q1", {:save, %{}})
    end

    test "plan_commit/1 names the files and hands on what permit/3 needs" do
      me = self()
      operation = %{"message" => "Fix it", "tree" => "t1", "head" => "h1"}

      file = fn path, change, turns ->
        %{"path" => path, "change" => change, "turns" => turns}
      end

      mock_rpc(
        decode_asserting(
          fn request -> send(me, request) end,
          {:value,
           %{
             "branch" => "fix/it",
             "new_branch" => true,
             "on_main" => false,
             "files" => [
               file.("a.md", "added", ["q1"]),
               file.("b.md", "deleted", :null),
               file.("c.bt", "changed", ["q1", "q2"])
             ],
             "hooks" => ["pre-commit"],
             "operation" => operation
           }}
        )
      )

      assert {:ok, plan} = Workspace.plan_commit(%{"message" => "Fix it ", "files" => ["a.md"]})
      assert_received %{"op" => "plan-commit", "message" => "Fix it ", "files" => ["a.md"]}

      assert plan == %{
               changes: [
                 %{what: "a.md, new", turns: ["q1"]},
                 %{what: "b.md, deleted", turns: nil},
                 %{what: "c.bt", turns: ["q1", "q2"]}
               ],
               message: "Fix it",
               branch: "fix/it",
               new_branch?: true,
               main?: false,
               hooks: ["pre-commit"],
               permit: operation
             }

      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, :closed}})
      assert {:error, _} = Workspace.plan_commit(%{})
    end

    test "plan_push/1 names the commits and hands on what permit/3 needs" do
      me = self()
      operation = %{"title" => "Fix it", "text" => :null, "head" => "0123456789ab"}
      commit = %{"id" => "0123456789ab", "subject" => "Fix", "files" => ["a.md"], "turn" => "q1"}

      mock_rpc(
        decode_asserting(
          fn request -> send(me, request) end,
          {:value,
           %{
             "branch" => "fix/it",
             "remote" => "origin",
             "address" => "https://github.com/ada/bank.git",
             "main" => "main",
             "commits" => [
               commit,
               Map.merge(commit, %{"id" => "ff", "turn" => :null, "more" => true})
             ],
             "top" => "/p",
             "prefix" => "sub/",
             "hooks" => ["pre-push"],
             "operation" => operation
           }}
        )
      )

      assert {:ok, plan} = Workspace.plan_push(%{"title" => "Fix it"})
      assert_received %{"op" => "plan-push", "title" => "Fix it"}

      assert plan == %{
               changes: [
                 %{id: "0123456789", what: "0123456789 Fix", turns: ["q1"], files: ["a.md"]},
                 %{id: "ff", what: "ff Fix, and more text", turns: nil, files: ["a.md"]}
               ],
               title: "Fix it",
               text: nil,
               branch: "fix/it",
               remote: "origin",
               address: "https://github.com/ada/bank.git",
               hooks: ["pre-push"],
               top: "/p",
               prefix: "sub/",
               permit: operation
             }

      mock_rpc(%{{:beamtalk_repl_ops, :request} => {:error, :closed}})
      assert {:error, _} = Workspace.plan_push(%{})
    end

    test "a push with a commit that has a file with keys is refused, also outside the project" do
      push = fn files, prefix ->
        commits = [
          %{"id" => "c2", "subject" => "take it out", "turn" => "q1", "files" => []},
          %{"id" => "c1", "subject" => "Fix", "turn" => "q1", "files" => files}
        ]

        plan =
          Map.new(~w(branch remote address main), &{&1, "x"})
          |> Map.merge(%{"commits" => commits, "top" => "/repo", "prefix" => prefix})
          |> Map.merge(%{"hooks" => [], "operation" => %{"title" => :null, "text" => :null}})

        mock_rpc(%{{:beamtalk_repl_ops, :request} => {:value, plan}})
        request = %{"tool_name" => "mcp__beamtalk__push", "tool_input" => %{"title" => nil}}
        Operation.mark(request, "/repo/" <> String.trim_trailing(prefix, "/")).operation
      end

      assert {:ok, %{kind: :push, changes: [_, change]} = plan} =
               push.(["app/a.md", "b.md"], "app/")

      refute is_map_key(change, :files) or is_map_key(plan, :top)

      for {files, prefix} <- [
            {["app/a.md", "app/.env"], "app/"},
            {["other/.env"], "app/"},
            {["x.pem"], ""},
            {["a\u202Eb.md"], ""}
          ] do
        assert {:error, why} = push.(files, prefix)
        assert why =~ "the commit c1 has #{inspect(List.last(files))}"
      end

      request = %{"tool_name" => "mcp__beamtalk__push", "tool_input" => %{"text" => 7}}
      assert %{operation: {:error, _}} = Operation.mark(request, "/repo")
    end

    test "revert_entries/1 sends the sequence numbers and reads what was left" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "revert-entries", "seqs" => [4, 7]} end,
          {:value,
           %{
             "reverted" => 1,
             "left" => [
               %{
                 "class" => "Counter",
                 "selector" => :null,
                 "reason" => "it was edited after that"
               }
             ]
           }}
        )
      )

      assert Workspace.revert_entries([4, 7]) ==
               {:ok, 1, [%{class: "Counter", selector: nil, reason: "it was edited after that"}]}

      mock_rpc(%{
        {:beamtalk_repl_ops, :request} => {:error, {:beamtalk_error, :revert_not_possible}}
      })

      assert Workspace.revert_entries([4]) == {:error, {:beamtalk_error, :revert_not_possible}}
    end

    test "put_back_entries/1 sends the sequence numbers and reads what was left" do
      left = %{"class" => "Counter", "selector" => "a", "reason" => "x", "edited_by" => "human"}

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "put-back-entries", "seqs" => [4, 7]} end,
          {:value, %{"put_back" => 1, "left" => [left]}}
        )
      )

      assert Workspace.put_back_entries([4, 7]) ==
               {:ok, 1, [%{class: "Counter", selector: "a", reason: "x", edited_by: "human"}]}
    end

    test "revert/3 dispatches revert-method, omitting an unknown side" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{
                     "op" => "revert-method",
                     "class" => "Counter",
                     "selector" => "increment"
                   }
          end,
          {:value, %{"class" => "Counter", "selector" => "increment"}}
        )
      )

      assert Workspace.revert("Counter", "increment") == {:ok, "Counter"}
    end

    test "revert/3 threads the side through and returns the structured error" do
      err = {:beamtalk_error, :not_revertable}

      mock_rpc(
        decode_asserting(
          fn request -> assert request["side"] == "class" end,
          {:error, err}
        )
      )

      assert Workspace.revert("Counter", "increment", "class") == {:error, err}
    end

    test "revert/3 sends an atom side as its wire string" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request["side"] == "instance" end,
          {:value, %{"class" => "Counter", "selector" => "increment"}}
        )
      )

      assert Workspace.revert("Counter", "increment", :instance) == {:ok, "Counter"}
    end

    test "revert/3 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.revert("Counter", "increment") == {:error, {:unreachable, :mock_scripted}}
    end

    test "revert/3 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.revert("Counter", "increment") == {:error, {:unexpected_reply, :odd}}
    end

    test "reload_file/1 dispatches reload-file and returns the reloaded class names" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{"op" => "reload-file", "path" => "src/counter.bt"}
          end,
          {:value, %{"classes" => ["Counter", "Greeter"]}}
        )
      )

      assert Workspace.reload_file("src/counter.bt") == {:ok, ["Counter", "Greeter"], []}
    end

    test "reload_file/1 returns the reload's warnings (BT-5776)" do
      warning = "Loaded, but Counter kept the old provisions of Greeting."

      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{"classes" => ["Counter"], "warnings" => [warning]}}
        )
      )

      assert Workspace.reload_file("src/counter.bt") == {:ok, ["Counter"], [warning]}
    end

    test "reload_file/1 returns the operation's structured error as is" do
      err = {:beamtalk_error, :file_not_found}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))
      assert Workspace.reload_file("src/missing.bt") == {:error, err}
    end

    test "reload_file/1 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.reload_file("src/counter.bt") == {:error, {:unreachable, :mock_scripted}}
    end

    test "reload_file/1 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.reload_file("src/counter.bt") == {:error, {:unexpected_reply, :odd}}
    end

    test "flush/0 dispatches `flush` with no params and returns the summary" do
      summary = %{"flushed" => 1, "files" => ["src/a.bt"], "skipped" => [], "conflicts" => []}

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "flush"} end,
          {:value, summary}
        )
      )

      assert Workspace.flush() == {:ok, summary}
    end

    test "flush/1 sends a selector scope, alone or with its class (BT-5297)" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{"op" => "flush", "class" => "Counter", "selector" => "increment"}
          end,
          {:value, %{"flushed" => 0}}
        )
      )

      assert {:ok, _} = Workspace.flush(class: "Counter", selector: "increment")
    end

    test "flush/1 sends the scope and the confirmation as the operation's own params" do
      mock_rpc(
        decode_asserting(
          fn request ->
            assert request == %{
                     "op" => "flush",
                     "class" => "Counter",
                     "confirm_destructive" => true
                   }
          end,
          {:value, %{"flushed" => 0}}
        )
      )

      assert {:ok, _} = Workspace.flush(class: "Counter", confirm_destructive: true)

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "flush", "kind" => "new-class"} end,
          {:value, %{}}
        )
      )

      assert {:ok, _} = Workspace.flush(kind: "new-class")

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "flush", "file" => "src/a.bt"} end,
          {:value, %{}}
        )
      )

      assert {:ok, _} = Workspace.flush(file: "src/a.bt")
    end

    test "flush/0 passes a structured error through" do
      err = {:beamtalk_error, :disk_full}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))

      assert Workspace.flush() == {:error, err}
    end

    test "flush/0 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.flush() == {:error, {:unreachable, :mock_scripted}}
    end

    test "flush/0 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.flush() == {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "change_history/0 and reload_findings/0" do
    test "change_history/0 dispatches `changes` and reduces the entries to pending rows" do
      entries = [
        %{
          "seq" => 1,
          "className" => "Counter",
          "selector" => "increment",
          "kind" => "instance",
          "intent" => "durable",
          "flushable" => true,
          "flushed" => false,
          "authorKind" => "human",
          "active" => true,
          "shadowed" => false,
          "clean" => false,
          "diff" => :null,
          "side" => "instance",
          "oldClass" => :null,
          "files" => ["/work/src/counter.bt", "/work/src/bank.bt"]
        },
        # Flushed (inactive), shadowed and clean entries stay out of the pane.
        %{"className" => "Counter", "selector" => "gone", "active" => false},
        %{"className" => "Counter", "selector" => "old", "active" => true, "shadowed" => true},
        %{"className" => "Counter", "selector" => "same", "active" => true, "clean" => true}
      ]

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "changes"} end,
          {:value, %{"entries" => entries}}
        )
      )

      assert {:ok, [row], false} = Workspace.change_history()

      assert %{
               class: "Counter",
               selector: "increment",
               kind: "instance",
               side: "instance",
               diff: nil,
               flushable: true,
               author_kind: "human",
               files: ["/work/src/counter.bt", "/work/src/bank.bt"]
             } = row
    end

    test "change_history/0 reads a null selector (a new-class entry) as the class placeholder" do
      entry = %{
        "className" => "Greeter",
        "selector" => :null,
        "kind" => "new-class",
        "side" => :null,
        "active" => true
      }

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"entries" => [entry]}}))

      assert {:ok, [%{selector: "(class)", side: nil}], false} = Workspace.change_history()
    end

    test "change_history/0 says when a pending entry may be missing (BT-5791)" do
      entry = %{"className" => "Counter", "selector" => "inc", "active" => true}

      for cut <- [true, false] do
        reply = %{"entries" => [entry], "truncated" => true, "pending_truncated" => cut}
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, reply}))
        assert {:ok, [%{class: "Counter"}], ^cut} = Workspace.change_history()
      end
    end

    test "change_history/0 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.change_history() == {:error, {:unreachable, :mock_scripted}}
    end

    test "change_history/0 passes an operation error through" do
      err = {:beamtalk_error, :no_changelog}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))
      assert Workspace.change_history() == {:error, err}
    end

    test "change_history/0 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.change_history() == {:error, {:unexpected_reply, :odd}}
    end

    test "statements/2 gives the parts of a text, or says why not" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "statements", "code" => "a\nb"} end,
          {:value, %{"statements" => ["a", "b"]}}
        )
      )

      assert Workspace.statements(self(), "a\nb") == {:ok, ["a", "b"]}

      for {reply, answer} <- [
            {{:error, :unknown_op}, {:error, :unknown_op}},
            {{:badrpc, :nodedown}, {:error, {:unreachable, :nodedown}}},
            {{:value, %{"statements" => []}},
             {:error, {:unexpected_reply, {:value, %{"statements" => []}}}}}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.statements(self(), "a") == answer
      end
    end

    test "command/1 gives what the line means, with nil for null" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "command", "line" => ":x"} end,
          {:value, %{"kind" => "unknown", "command" => ":x", "nearest" => :null}}
        )
      )

      assert Workspace.command(":x") ==
               {:ok, %{"kind" => "unknown", "command" => ":x", "nearest" => nil}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :unknown_op}))
      assert Workspace.command(":x") == {:error, :unknown_op}
    end

    test "load_project/2 sends load-project for the session, on the long timeout" do
      test_pid = self()
      error = %{"path" => "some_dep", "message" => "failed"}

      :meck.expect(:erpc, :call, fn _node, :beamtalk_repl_ops, :request, args, timeout ->
        send(test_pid, {:sent, args, timeout})
        {:load_project, ["Counter"], [error], "Reloaded 1 of 1 files", ["a warning"]}
      end)

      assert Workspace.load_project(test_pid, "r1") ==
               {:ok,
                %{
                  "classes" => ["Counter"],
                  "errors" => [error],
                  "summary" => "Reloaded 1 of 1 files",
                  "warnings" => ["a warning"]
                }}

      # A project may take longer to compile than a lookup or an evaluation.
      assert_received {:sent, ["load-project", %{"run" => "r1"}, ^test_pid], 600_000}

      for {reply, answer} <- [
            {{:error, :denied}, {:error, :denied}},
            {{:badrpc, :timeout}, {:error, {:unreachable, :timeout}}},
            {:odd, {:error, {:unexpected_reply, :odd}}}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.load_project(test_pid) == answer
      end
    end

    test "erlang_help/2 gives the text of a module or a function" do
      for {function, sent} <- [{nil, %{}}, {"reverse", %{"function" => "reverse"}}] do
        expected = Map.merge(%{"op" => "erlang-help", "module" => "lists"}, sent)

        mock_rpc(
          decode_asserting(fn request -> assert request == expected end, {:docs, "the text"})
        )

        assert Workspace.erlang_help("lists", function) == {:ok, "the text"}
      end

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :gone}))
      assert Workspace.erlang_help("lists", nil) == {:error, :gone}
    end

    test "input_finished/2 gives the answer, or says why there is none" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "input-finished", "code" => "1 +"} end,
          {:value, %{"finished" => false}}
        )
      )

      assert Workspace.input_finished(self(), "1 +") == {:ok, false}

      for {reply, answer} <- [
            {{:value, %{"finished" => true}}, {:ok, true}},
            {{:error, :unknown_op}, {:error, :unknown_op}},
            {{:badrpc, :timeout}, {:error, {:unreachable, :timeout}}},
            {{:value, %{}}, {:error, {:unexpected_reply, {:value, %{}}}}}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.input_finished(self(), "1") == answer
      end
    end

    test "reload_findings/0 dispatches `reload-findings` and normalizes each finding + its sites" do
      finding = %{
        "owner" => "Greeter",
        "changedClass" => "Counter",
        "selector" => "greet",
        "classification" => "breaking",
        "severity" => "error",
        "category" => :null,
        "message" => "Counter no longer responds to #foo",
        "note" => "see migration guide",
        "sites" => [%{"method" => "greet", "classSide" => true, "line" => 12}],
        "start" => 0,
        "end" => 4
      }

      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "reload-findings"} end,
          {:value, %{"findings" => [finding]}}
        )
      )

      assert {:ok, [normalized]} = Workspace.reload_findings()
      assert normalized.owner == "Greeter"
      assert normalized.changed_class == "Counter"
      assert normalized.category == nil
      assert normalized.note == "see migration guide"
      assert normalized.sites == [%{method: "greet", class_side: true, line: 12}]
    end

    test "reload_findings/0 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.reload_findings() == {:error, {:unreachable, :mock_scripted}}
    end

    test "reload_findings/0 degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.reload_findings() == {:error, {:unexpected_reply, :odd}}
    end

    test "normalize_reload_event/1 projects a ReloadCheckCompleted announcement" do
      event = %{
        changedClass: :Counter,
        checkedOwners: [:Greeter, :Widget],
        findings: [
          %{
            owner: :Greeter,
            changed_class: :Counter,
            selector: :greet,
            classification: :breaking,
            severity: :error,
            category: nil,
            message: "boom",
            note: nil,
            sites: []
          }
        ]
      }

      assert {"Counter", ["Greeter", "Widget"], [%{owner: "Greeter"}]} =
               Workspace.normalize_reload_event(event)
    end
  end

  describe "git operations (ADR 0082, BT-2586, BT-5205)" do
    @git_file %{"path" => "src/a.bt", "index" => "unmodified", "worktree" => "modified"}

    test "git_status/0 dispatches `git-status` and reads the files into atom-keyed maps" do
      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "git-status"} end,
          {:value,
           %{
             "branch" => "main",
             "upstream" => :null,
             "ahead" => 1,
             "behind" => 0,
             "truncated" => false,
             "files" => [@git_file, %{@git_file | "path" => "x.bt", "worktree" => "weird_new"}]
           }}
        )
      )

      assert Workspace.git_status() ==
               {:ok,
                %{
                  branch: "main",
                  upstream: nil,
                  ahead: 1,
                  behind: 0,
                  truncated: false,
                  files: [
                    %{path: "src/a.bt", index: :unmodified, worktree: :modified},
                    # A status word this node does not know stays text: no atom is made.
                    %{path: "x.bt", index: :unmodified, worktree: "weird_new"}
                  ]
                }}
    end

    test "git_status/0 passes an operation error through" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :not_a_repo}))
      assert Workspace.git_status() == {:error, :not_a_repo}
    end

    test "git_status/0 surfaces a badrpc as unreachable and a bad reply as unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.git_status() == {:error, {:unreachable, :mock_scripted}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.git_status() == {:error, {:unexpected_reply, :odd}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"nope" => 1}}))
      assert Workspace.git_status() == {:error, {:unexpected_reply, {:value, %{"nope" => 1}}}}
    end

    test "git_diff/1 dispatches `git-diff` with the path as a structured param" do
      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "git-diff", "path" => "src/foo.bt"} end,
          {:value,
           %{"path" => "src/foo.bt", "worktree" => "w", "staged" => "s", "truncated" => true}}
        )
      )

      assert Workspace.git_diff("src/foo.bt") ==
               {:ok, %{worktree: "w", staged: "s", truncated: true, version: nil}}
    end

    test "git_diff/1 passes a refused path through, and degrades odd replies" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :invalid_argument}))
      assert Workspace.git_diff("../x") == {:error, :invalid_argument}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.git_diff("a.bt") == {:error, {:unexpected_reply, :odd}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.git_diff("a.bt") == {:error, {:unreachable, :mock_scripted}}
    end

    test "git_log/1 dispatches `git-log` with the count and reads commits into atom keys" do
      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "git-log", "count" => 5} end,
          {:value,
           %{
             "limit" => 5,
             "commits" => [
               %{
                 "sha" => "abc123",
                 "short_sha" => "abc",
                 "subject" => "s",
                 "author" => "a",
                 "ts" => "t",
                 "extra" => 1
               }
             ]
           }}
        )
      )

      assert Workspace.git_log(5) ==
               {:ok, [%{sha: "abc123", short_sha: "abc", subject: "s", author: "a", ts: "t"}]}
    end

    test "git_log/1 passes errors through and degrades odd replies" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :not_a_repo}))
      assert Workspace.git_log(5) == {:error, :not_a_repo}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.git_log(5) == {:error, {:unexpected_reply, :odd}}
    end

    test "git_revert_file/2 sends the version of the diff that was shown" do
      mock_rpc(
        decode_asserting(
          fn req ->
            assert req == %{"op" => "git-revert-file", "path" => "a.bt", "shown" => "v1"}
          end,
          {:value, %{"path" => "a.bt"}}
        )
      )

      assert Workspace.git_revert_file("a.bt", "v1") == {:ok, nil}
    end

    test "git_commit/2 sends the message as it is, with the branch that was shown" do
      message = "wip; $(rm -rf /)"

      mock_rpc(
        decode_asserting(
          fn req ->
            assert req == %{"op" => "git-commit", "message" => message, "branch" => "main"}
          end,
          {:value, %{"committed" => true}}
        )
      )

      assert Workspace.git_commit(message, "main") == {:ok, nil}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :nothing_staged}))
      assert Workspace.git_commit("wip", "main") == {:error, :nothing_staged}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.git_commit("wip", "main") == {:error, {:unexpected_reply, :odd}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.git_commit("wip", "main") == {:error, {:unreachable, :mock_scripted}}
    end

    test "git_branch/0 reads what is checked out, with nil for what there is not" do
      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "git-branch"} end,
          {:value,
           %{
             "branch" => "x",
             "remote" => "origin",
             "main" => :null,
             "unpushed" => 2,
             "page" => :null,
             "command" => "git push -u origin x"
           }}
        )
      )

      assert Workspace.git_branch() ==
               {:ok,
                %{
                  name: "x",
                  remote: "origin",
                  main: nil,
                  unpushed: 2,
                  page: nil,
                  command: "git push -u origin x"
                }}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :not_a_repo}))
      assert Workspace.git_branch() == {:error, :not_a_repo}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.git_branch() == {:error, {:unexpected_reply, :odd}}
    end

    test "git_push/2 sends the branch, whether main may go, and where the ssh agent is" do
      agent = System.get_env("SSH_AUTH_SOCK")

      on_exit(fn ->
        if agent,
          do: System.put_env("SSH_AUTH_SOCK", agent),
          else: System.delete_env("SSH_AUTH_SOCK")
      end)

      sends = fn expected ->
        mock_rpc(
          decode_asserting(
            fn req -> assert req == expected end,
            {:value,
             %{
               "pushed" => true,
               "branch" => "x",
               "remote" => "origin",
               "main" => "main",
               "page" => :null
             }}
          )
        )
      end

      System.put_env("SSH_AUTH_SOCK", "/run/agent")

      sends.(%{
        "op" => "git-push",
        "branch" => "x",
        "main_too" => true,
        "ssh_auth_sock" => "/run/agent"
      })

      assert Workspace.git_push("x", true) ==
               {:ok, %{pushed: true, remote: "origin", main: "main", page: nil}}

      System.put_env("SSH_AUTH_SOCK", "")
      sends.(%{"op" => "git-push", "branch" => "x", "main_too" => false})
      assert {:ok, %{pushed: true}} = Workspace.git_push("x", false)

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :behind}))
      assert Workspace.git_push("x", false) == {:error, :behind}
    end

    test "git_new_branch/1 sends the name as it is, and reads what a hook said" do
      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "git-new-branch", "name" => "a;b"} end,
          {:value, %{"branch" => "a;b", "hook" => "no"}}
        )
      )

      assert Workspace.git_new_branch("a;b") == {:ok, %{name: "a;b", hook: "no"}}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :taken}))
      assert Workspace.git_new_branch("x") == {:error, :taken}
    end

    # Each wrapper sends ITS OWN op and params: a copy/paste routing mistake
    # (unstage calling `git-stage`) fails the request assertion.
    for {fun, op, arg, param} <- [
          {:git_stage, "git-stage", "a.bt", "path"},
          {:git_unstage, "git-unstage", "a.bt", "path"},
          {:git_revert_file, "git-revert-file", "a.bt", "path"}
        ] do
      test "#{fun}/1 sends `#{op}` with `#{param}` and answers {:ok, nil}" do
        arg = unquote(arg)
        op = unquote(op)
        param = unquote(param)

        mock_rpc(
          decode_asserting(
            fn req -> assert req == %{"op" => op, param => arg} end,
            {:value, %{"path" => arg}}
          )
        )

        assert apply(Workspace, unquote(fun), [arg]) == {:ok, nil}
      end

      test "#{fun}/1 passes an error through and degrades an unrecognised reply" do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :nothing_staged}))
        assert apply(Workspace, unquote(fun), ["a.bt"]) == {:error, :nothing_staged}

        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
        assert apply(Workspace, unquote(fun), ["a.bt"]) == {:error, {:unexpected_reply, :odd}}

        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

        assert apply(Workspace, unquote(fun), ["a.bt"]) ==
                 {:error, {:unreachable, :mock_scripted}}
      end
    end
  end

  describe "supervision/1" do
    test "says the name, the supervisor and whether it starts the object again" do
      term = {:beamtalk_object, :Counter, :counter, self()}
      info = %{"alive" => true, "registeredName" => "tally", "supervisor" => "Shop"}
      none = %{info | "registeredName" => :null, "supervisor" => :null}

      for {reply, expected} <- [
            {{:value, Map.put(info, "startsAgain", true)},
             {:ok, %{name: "tally", supervisor: "Shop", starts_again: true}}},
            {{:value, Map.put(none, "startsAgain", :null)},
             {:ok, %{name: nil, supervisor: nil, starts_again: nil}}},
            {{:value, %{"alive" => false}}, {:error, :not_inspectable}},
            {{:error, :no}, {:error, :no}},
            {:odd, {:error, {:unexpected_reply, :odd}}}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.supervision(term) == expected
      end

      assert Workspace.supervision(1) == {:error, :not_inspectable}
    end
  end

  describe "info/0 and autoflush/0 (BT-2590, BT-5204)" do
    @info %{
      "version" => %{
        "runtime_version" => "1.2.3",
        "protocol_version" => "2.0",
        "otp_release" => "27",
        "erts_version" => "15",
        "future_field" => "kept"
      },
      "node" => "workspace@host",
      "workspace_id" => "ws-1",
      "settings" => %{"autoflush" => true},
      "project" => %{
        "name" => "bank",
        "dependencies" => ["http"],
        "supervisor" => "BankSupervisor",
        "texts" => ["README.md"]
      },
      "application" => %{
        "state" => "failed",
        "name" => "bank",
        "reason" => "BANK_DB is not set",
        "report" => "BANK_DB is not set",
        "unset" => ["BANK_DB"],
        "missing" => ["BANK_DB"]
      }
    }

    @bank %{
      name: "bank",
      dependencies: ["http"],
      supervisor: "BankSupervisor",
      texts: ["README.md"]
    }

    @application %{
      state: "failed",
      name: "bank",
      reason: "BANK_DB is not set",
      report: "BANK_DB is not set",
      missing: ["BANK_DB"]
    }

    test "info/0 dispatches `info` and keeps the version report's atom keys" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "info"} end,
          {:value, @info}
        )
      )

      assert {:ok, info} = Workspace.info()

      assert info == %{
               version: %{
                 # A key a newer workspace adds is kept, never turned into an atom.
                 "future_field" => "kept",
                 runtime_version: "1.2.3",
                 protocol_version: "2.0",
                 otp_release: "27",
                 erts_version: "15"
               },
               node: "workspace@host",
               workspace_id: "ws-1",
               settings: %{autoflush: true},
               project: @bank,
               application: @application
             }
    end

    test "application/0 answers nil without one, or from a workspace too old to say" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, @info}))
      assert Workspace.application() == Map.put(@application, :workspace, "ws-1")

      # The id of a workspace that nobody named.
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{@info | "workspace_id" => "a3b7a356f72b"}}
        )
      )

      assert Workspace.application() == Map.put(@application, :workspace, nil)

      none = %{"state" => "none", "name" => nil}

      for reply <- [
            {:value, %{@info | "application" => none}},
            {:value, Map.delete(@info, "application")}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.application() == nil
      end

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.application() == {:error, {:unreachable, :mock_scripted}}
    end

    test "application/0 answers for a needed package without an application, too" do
      failed = %{@info["application"] | "name" => nil}

      mock_rpc(
        decode_ok({:beamtalk_repl_ops, :request}, {:value, %{@info | "application" => failed}})
      )

      assert %{state: "failed", name: nil, reason: "BANK_DB is not set"} = Workspace.application()
    end

    test "start_application/0 answers how the application is then" do
      mock_rpc(
        decode_asserting(
          fn request -> assert request == %{"op" => "start-application"} end,
          {:value, @info["application"]}
        )
      )

      assert Workspace.start_application() == {:ok, @application}

      for {reply, answer} <- [
            {{:error, :denied}, {:error, :denied}},
            {{:badrpc, :timeout}, {:error, {:unreachable, :timeout}}},
            {:odd, {:error, {:unexpected_reply, :odd}}}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.start_application() == answer
      end
    end

    test "project/0 answers the project, or nil when there is none or it cannot be told" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, @info}))
      assert Workspace.project() == Map.put(@bank, :beamtalk, "1.2.3")

      # A workspace that is too old to say, or cannot.
      for project <- [%{"name" => "bank"}, %{"name" => "bank", "dependencies" => nil}] do
        mock_rpc(
          decode_ok({:beamtalk_repl_ops, :request}, {:value, %{@info | "project" => project}})
        )

        assert Workspace.project() ==
                 %{
                   name: "bank",
                   dependencies: nil,
                   supervisor: nil,
                   texts: [],
                   beamtalk: "1.2.3"
                 }
      end

      for reply <- [
            {:value, %{@info | "project" => nil}},
            {:value, Map.delete(@info, "project")},
            {:badrpc, :mock_scripted}
          ] do
        mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, reply))
        assert Workspace.project() == nil
      end
    end

    test "info/0 surfaces a badrpc, an operation error and an odd reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.info() == {:error, {:unreachable, :mock_scripted}}

      err = {:beamtalk_error, :unknown_op}
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, err}))
      assert Workspace.info() == {:error, err}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.info() == {:error, {:unexpected_reply, :odd}}
    end

    test "autoflush/0 reads the boolean setting from `info`" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, @info}))
      assert Workspace.autoflush() == true

      off = put_in(@info, ["settings", "autoflush"], false)
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, off}))
      assert Workspace.autoflush() == false
    end

    test "a non-boolean setting is off, and one that can't be read is an error" do
      odd = put_in(@info, ["settings", "autoflush"], "yes")
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, odd}))
      assert Workspace.autoflush() == false

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.autoflush() == {:error, {:unreachable, :mock_scripted}}
    end
  end

  describe "render_term/1 and render_error/1 (surface-consistent display)" do
    test "render_term/1 formats the term_to_json value via format_value/1" do
      mock_rpc(%{{:beamtalk_repl_ops, :render} => %{"items" => [1, 2]}})
      assert Workspace.render_term(%{items: [1, 2]}) == "{items: #(1, 2)}"
    end

    test "render_term/1 falls back to inspect/1 when the formatter is unreachable" do
      mock_rpc(%{{:beamtalk_repl_ops, :render} => {:badrpc, :mock_scripted}})
      assert Workspace.render_term(:some_value) == inspect(:some_value)
    end

    test "no value is shown when the formatter is unreachable: it may hold a secret (BT-6812)" do
      mock_rpc(%{{:beamtalk_repl_ops, :render} => {:badrpc, :mock_scripted}})
      value = %{:"$beamtalk_class" => :ApiKey, :key => "zqxv-key-marker"}

      for term <- [value, [value], {:ok, value}, %{a: %{value => 1}}, [1 | value]] do
        refute Workspace.render_term(term) =~ "zqxv-key-marker"
      end

      assert Workspace.render_term([1, {:ok, 2}]) == "[1, {:ok, 2}]"
    end

    test "render_error/1 renders a structured error locally, with no remote call (BT-5728)" do
      # Any rpc here would be a remote call on the error path: fail the test.
      :meck.expect(:erpc, :call, fn _node, mod, fun, args, _timeout ->
        flunk("render_error/1 made a remote call: #{mod}:#{fun}/#{length(args)}")
      end)

      err =
        {:beamtalk_error, :does_not_understand, :Counter, :foo,
         {:beamtalk_string, "Counter has no #foo"}, {:beamtalk_string, "Check spelling"}, %{}}

      assert Workspace.render_error(err) ==
               "Counter has no #foo\nHint: Check spelling"

      assert Workspace.render_error({:unreachable, :nodedown}) =~ "not reachable"
    end
  end

  describe "list_bindings/1" do
    test "returns name-sorted {name, term} pairs on success" do
      mock_rpc(%{{:beamtalk_repl_ops, :session_bindings} => {:ok, %{y: 2, x: 1}}})
      assert Workspace.list_bindings(self()) == [{"x", 1}, {"y", 2}]
    end

    test "surfaces a badrpc as unreachable" do
      mock_rpc(%{{:beamtalk_repl_ops, :session_bindings} => {:badrpc, :mock_scripted}})
      assert Workspace.list_bindings(self()) == {:error, {:unreachable, :mock_scripted}}
    end

    test "surfaces a structured error (a session that has ended)" do
      mock_rpc(%{{:beamtalk_repl_ops, :session_bindings} => {:error, :session_gone}})
      assert Workspace.list_bindings(self()) == {:error, :session_gone}
    end

    test "degrades an unrecognised reply to unexpected_reply" do
      mock_rpc(%{{:beamtalk_repl_ops, :session_bindings} => :odd})
      assert Workspace.list_bindings(self()) == {:error, {:unexpected_reply, :odd}}
    end
  end

  describe "inspect_value/1 + pid_stats/1 — inspector term dispatch (BT-2634/BT-2635/BT-2489)" do
    test "an object handle inspects its instance fields" do
      pid = self()

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:inspect, %{"count" => 1}}))

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, pid}) ==
               {:ok, %{"count" => 1}}
    end

    test "an object handle wraps a non-map inspect payload" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:inspect, "raw state"}))

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, self()}) ==
               {:ok, "raw state"}
    end

    test "an object handle propagates an inspect error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :boom}))

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, :boom}
    end

    test "an object handle sends the live pid to `inspect`, formatting nothing client-side" do
      pid = self()

      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "inspect", "actor" => pid} end,
          {:inspect, %{"count" => 1}}
        )
      )

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, pid}) ==
               {:ok, %{"count" => 1}}
    end

    test "an object handle whose inspect dispatch badrpcs is unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "an object handle whose inspect dispatch reply is wholly unrecognised" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))

      assert Workspace.inspect_value({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, {:unexpected_reply, :odd}}
    end

    test "a supervisor handle lists its children through the `children` op" do
      pid = self()
      row = %{"label" => "worker", "className" => "Widget", "handle" => nil}

      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "children", "supervisor" => pid} end,
          {:children, %{"children" => [row], "truncated" => false}}
        )
      )

      assert Workspace.inspect_value({:beamtalk_supervisor, "Sup", Sup, pid}) ==
               {:ok, {:supervisor_children, [row], false}}
    end

    test "supervisor_children/1 carries the runtime's truncated flag" do
      row = %{"label" => "worker", "handle" => nil}

      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:children, %{"children" => [row], "truncated" => true}}
        )
      )

      assert Workspace.supervisor_children(self()) == {:ok, [row], true}

      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:children, %{"children" => [row]}}))
      assert Workspace.supervisor_children(self()) == {:ok, [row], false}
    end

    test "a supervisor handle propagates a children error" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :dead}))

      assert Workspace.inspect_value({:beamtalk_supervisor, "Sup", Sup, self()}) ==
               {:error, :dead}
    end

    test "supervisor_children/1 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.supervisor_children(self()) == {:error, {:unreachable, :mock_scripted}}
    end

    test "supervisor_children/1 degrades an unrecognised reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))
      assert Workspace.supervisor_children(self()) == {:error, {:unexpected_reply, :odd}}
    end

    test "a bare pid degrades to a minimal process-info snapshot (`process-info` op)" do
      pid = self()

      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "process-info", "pid" => pid} end,
          {:value,
           %{
             "pid" => "<0.1.0>",
             "alive" => true,
             "status" => "waiting",
             "message_queue_len" => 0,
             "memory" => 100,
             "reductions" => 5
           }}
        )
      )

      assert Workspace.inspect_value(pid) ==
               {:ok,
                %{
                  "status" => "waiting",
                  "message_queue_len" => 0,
                  "memory" => 100,
                  "reductions" => 5
                }}
    end

    test "a bare pid handle degrades to an empty snapshot for a dead process" do
      mock_rpc(
        decode_ok(
          {:beamtalk_repl_ops, :request},
          {:value, %{"pid" => "<0.1.0>", "alive" => false}}
        )
      )

      assert Workspace.inspect_value(self()) == {:ok, %{}}
    end

    test "a bare pid handle degrades to an empty snapshot when the workspace is unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))
      assert Workspace.inspect_value(self()) == {:ok, %{}}
    end

    test "a non-ref term is not inspectable" do
      assert Workspace.inspect_value("just a string") == {:error, :not_inspectable}
      assert Workspace.inspect_value(42) == {:error, :not_inspectable}
    end

    test "pid_stats/1 returns the metrics map for an object handle" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:value, %{"memory" => 1024}}))

      assert Workspace.pid_stats({:beamtalk_object, "Counter", Counter, self()}) ==
               {:ok, %{"memory" => 1024}}
    end

    test "pid_stats/1 propagates an error from the pid-stats op" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:error, :dead}))

      assert Workspace.pid_stats({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, :dead}
    end

    test "pid_stats/1 sends the live pid to `pid-stats`" do
      pid = self()

      mock_rpc(
        decode_asserting(
          fn req -> assert req == %{"op" => "pid-stats", "actor" => pid} end,
          {:value, %{"memory" => 1}}
        )
      )

      assert Workspace.pid_stats({:beamtalk_object, "Counter", Counter, pid}) ==
               {:ok, %{"memory" => 1}}
    end

    test "pid_stats/1 surfaces a badrpc as unreachable" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, {:badrpc, :mock_scripted}))

      assert Workspace.pid_stats({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, {:unreachable, :mock_scripted}}
    end

    test "pid_stats/1 degrades a wholly unrecognised dispatch reply to unexpected_reply" do
      mock_rpc(decode_ok({:beamtalk_repl_ops, :request}, :odd))

      assert Workspace.pid_stats({:beamtalk_object, "Counter", Counter, self()}) ==
               {:error, {:unexpected_reply, :odd}}
    end

    test "pid_stats/1 rejects a non-pid-backed term" do
      assert Workspace.pid_stats("not a handle") == {:error, :not_inspectable}
    end
  end

  describe "bounded rpc (BT-5081)" do
    test "a timed-out workspace call surfaces as :unreachable, never a hang or crash" do
      :meck.expect(:erpc, :call, fn _node, _mod, _fun, _args, _timeout ->
        :erlang.error({:erpc, :timeout})
      end)

      assert Workspace.actors() == {:error, {:unreachable, :timeout}}
      assert Workspace.eval(self(), "1 + 1") == {:error, {:unreachable, :timeout}, "", []}
      assert Workspace.complete(self(), "Int") == {:error, {:unreachable, :timeout}}
    end

    test "every call carries a finite timeout, and eval gets the longest one" do
      test_pid = self()

      :meck.expect(:erpc, :call, fn _node, mod, fun, args, timeout ->
        send(test_pid, {:rpc_timeout, mod, fun, List.first(args), timeout})

        case {mod, fun} do
          {:beamtalk_repl_ops, :request} -> {:ok, 2, "", []}
        end
      end)

      assert {:ok, 2, "", []} = Workspace.eval(self(), "1 + 1")
      assert {:ok, 2, "", []} = Workspace.eval(self(), "1 + 1")

      # eval is ONE op-layer call (BT-5201) carrying the long eval bound.
      assert_received {:rpc_timeout, :beamtalk_repl_ops, :request, "eval", eval_timeout}
      assert eval_timeout == Workspace.rpc_eval_timeout()
      assert eval_timeout > 10_000
      refute_received {:rpc_timeout, :beamtalk_repl_protocol, _, _, _}
    end

    test "close_session/1 bounds its one call by the short interactive timeout (BT-5199)" do
      test_pid = self()

      :meck.expect(:erpc, :call, fn _node, mod, fun, _args, timeout ->
        send(test_pid, {:rpc_timeout, mod, fun, timeout})
        {:status, :ok}
      end)

      assert Workspace.close_session(self()) == :ok

      # One call now: the decode/get_params prelude is gone (BT-5201).
      assert_received {:rpc_timeout, :beamtalk_repl_ops, :request, timeout}
      refute_received {:rpc_timeout, _, _, _}
      assert timeout <= 5_000, "close waited up to #{inspect(timeout)} ms"
    end

    test "render_terms/1 renders every term with ONE round-trip, in order" do
      test_pid = self()

      :meck.expect(:erpc, :call, fn _node,
                                    :beamtalk_repl_ops,
                                    :render,
                                    [:values, terms],
                                    _timeout ->
        send(test_pid, {:round_trip, length(terms)})
        Enum.map(terms, &Integer.to_string/1)
      end)

      assert Workspace.render_terms([1, 2, 3]) == ["1", "2", "3"]
      assert_received {:round_trip, 3}
      refute_received {:round_trip, _}
    end

    test "class_names/1 asks once for all terms, and does without an answer" do
      :meck.expect(:erpc, :call, fn _node, :beamtalk_repl_ops, :render, [:classes, [1, []]], _ ->
        ["Integer", "List"]
      end)

      assert Workspace.class_names([1, []]) == ["Integer", "List"]
      assert Workspace.class_names([]) == []

      :meck.expect(:erpc, :call, fn _node, _module, _function, _args, _timeout ->
        :erlang.error({:erpc, :noconnection})
      end)

      assert Workspace.class_names([1, []]) == [nil, nil]
    end

    test "name_term/3 gives a term a name, or says why not" do
      session = self()

      :meck.expect(:erpc, :call, fn _node,
                                    :beamtalk_repl_ops,
                                    :session_bind,
                                    [^session, name, 5],
                                    _timeout ->
        if name == "n", do: :ok, else: {:error, :refused}
      end)

      assert Workspace.name_term(session, "n", 5) == :ok
      assert Workspace.name_term(session, "N", 5) == {:error, :refused}
    end

    test "render_terms/1 degrades per term when the batch fails" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :render, [:values, _terms], _timeout ->
          :erlang.error({:erpc, :timeout})

        _node, :beamtalk_repl_ops, :render, [:value, 2], _timeout ->
          "two"

        _node, :beamtalk_repl_ops, :render, [:value, _term], _timeout ->
          :erlang.error({:erpc, :timeout})
      end)

      assert Workspace.render_terms([1, 2]) == ["1", "two"]
    end

    test "a runtime-side eval timeout (a remote exit) is reported as :timeout" do
      :meck.expect(:erpc, :call, fn
        _node, :beamtalk_repl_ops, :request, _args, _t ->
          :erlang.exit({:exception, {:timeout, {:gen_server, :call, []}}})
      end)

      assert Workspace.eval(self(), "[true] whileTrue") ==
               {:error, {:unreachable, :timeout}, "", []}
    end

    test "a remote exception keeps the {:badrpc, {:EXIT, _}} shape" do
      :meck.expect(:erpc, :call, fn _node, _m, _f, _a, _t ->
        :erlang.error({:exception, :boom, []})
      end)

      assert {:error, {:unreachable, {:EXIT, {:boom, []}}}} = Workspace.actors()
    end
  end
end
