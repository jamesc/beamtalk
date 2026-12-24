# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.ClassModalsTest do
  @moduledoc """
  Direct unit tests for `BtAttachWeb.Live.ClassModals` (BT-3298), driving its
  `handle_event/3` clauses and the create/rename/remove data model against a
  hand-built `%Phoenix.LiveView.Socket{}` and the fully-stubbed workspace
  client (`BtAttachWeb.StubWorkspaceClient`, BT-2554) — no full LiveView
  mount, no real workspace node. Mirrors `BtAttachWeb.Live.MethodEditorTest`
  (BT-3296) and `BtAttachWeb.Live.SystemBrowserTest` (BT-3297), the
  precedent this extraction follows.

  Covers the branches BT-3298's acceptance criteria calls out specifically:
  new-class/new-method validation errors and rename submit validation.
  """
  use ExUnit.Case, async: false

  alias BtAttachWeb.Live.ClassModals
  alias BtAttachWeb.StubWorkspaceClient
  alias BtAttachWeb.WorkspaceLive

  # ── one-off workspace-client overrides (BT-3311) ────────────────────────
  #
  # `BtAttachWeb.StubClientOverrides` fills in every callback the module below
  # does not define with a delegate to `StubWorkspaceClient`, so each of these
  # models exactly one degraded server response instead of restating the
  # whole stub surface (AGENTS.md no-duplicate-implementations) — the same
  # pattern `MethodEditorTest`/`WorkspaceLivePanesTest` use.

  # Every refactor op refuses (BT-5728): the workspace's structured error comes
  # back as `{:error, reason}` and renders in the action's own status line.
  defmodule RefactorErrorClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def remove_method(_class, _selector, _side, _author), do: {:error, :selector_not_found}
    def remove_class(_class, _author), do: {:error, :selector_not_found}
    def rename_class(_class, _new_name, _author), do: {:error, :selector_not_found}

    def rename_method(_class, _selector, _new_selector, _side, _author),
      do: {:error, :selector_not_found}
  end

  # A refactor op that went live but could not record its ChangeLog entry.
  defmodule RefactorWarningClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def remove_method(_class, _selector, _side, _author), do: {:ok, ["not recorded"]}
  end

  # The calls the stub recorded, oldest first.
  defp calls, do: Enum.reverse(StubWorkspaceClient.calls())

  # BT-5728: a removal or rename must not evaluate anything. Any `eval` fails
  # the test; every other call is the stub's (which records it).
  defmodule NoEvalClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def eval(_pid, code), do: raise("a removal or rename sent an eval: #{code}")
  end

  defp forbid_eval, do: Application.put_env(:bt_attach, :workspace_client, NoEvalClient)

  # `new_class/3` fails — `dispatch_new_class/5`'s error branch, kept
  # in-modal (never the method-editor's shared `save_error`).
  defmodule NewClassErrorClient do
    @moduledoc false
    use BtAttachWeb.StubClientOverrides

    def new_class(_source, _path, _author), do: {:error, :disk_full}
  end

  setup do
    Application.put_env(:bt_attach, :workspace_client, StubWorkspaceClient)
    {:ok, _} = StubWorkspaceClient.start_state()

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      StubWorkspaceClient.stop_state(2_000)
    end)

    :ok
  end

  # A bare, disconnected socket carrying exactly the assigns ClassModals'
  # functions read — the subset of `WorkspaceLive.bind_session/3`'s init
  # relevant to the New Class/Rename modals and the tabbed method editor's
  # Remove/Rename actions (mirroring `MethodEditorTest.base_socket/1`, since
  # this module cross-calls `BtAttachWeb.Live.MethodEditor` the same way).
  # `role: :owner` by default (most tests aren't about RBAC); override per
  # test.
  defp base_socket(overrides \\ %{}) do
    assigns =
      %{
        __changed__: %{},
        current_user: nil,
        role: :owner,
        session_id: "sess-1",
        session_pid: self(),
        tabs: [],
        active_tab: nil,
        editor_rev: 0,
        doc_expanded: false,
        native_view: nil,
        native_source: "all",
        native_source_chosen: false,
        edit_class: "",
        edit_selector: "",
        edit_source: "",
        edit_selection: nil,
        save_result: nil,
        save_error: nil,
        flush_result: nil,
        flush_error: nil,
        save_echo_pending: false,
        source_refresh_pending: false,
        browser_classes: [],
        browser_source: "all",
        browser_source_chosen: true,
        browser_error: nil,
        selected_class: nil,
        selected_protocol: nil,
        autoflush: false,
        changes: [],
        changes_error: nil,
        expanded_changes: MapSet.new(),
        dock_tab: "workspace",
        git_status: nil,
        git_log: [],
        browser_side: "instance",
        new_class_open: false,
        new_class_error: nil,
        new_class_name: "",
        new_class_super: "Object",
        rename_open: false,
        rename_kind: nil,
        rename_class: nil,
        rename_side: nil,
        rename_old_selector: nil,
        rename_new_name: "",
        rename_error: nil,
        show_settings: false,
        nav_popover: nil
      }
      |> Map.merge(overrides)

    %Phoenix.LiveView.Socket{
      assigns: assigns,
      private: %{live_temp: %{}, lifecycle: %Phoenix.LiveView.Lifecycle{}}
    }
  end

  defp method_tab(id, class, selector, opts \\ []) do
    %{
      id: id,
      kind: :method,
      class: class,
      side: Keyword.get(opts, :side, "instance"),
      selector: selector,
      source: "#{selector} => self",
      base: "#{selector} => self",
      dirty: false,
      disk_differs: false,
      runtime_only: false,
      synthetic: false,
      disk_source: "#{selector} => self",
      doc: nil,
      signature: nil,
      native_module: nil,
      native_delegate: false,
      class_modifiers: [],
      class_native: false,
      source_origin: nil,
      package: nil,
      new: Keyword.get(opts, :new, false)
    }
  end

  defp def_tab(id, class) do
    %{
      id: id,
      kind: :def,
      class: class,
      side: nil,
      selector: nil,
      source: "Object subclass: #{class}",
      base: "Object subclass: #{class}",
      dirty: false,
      disk_differs: false,
      runtime_only: false,
      disk_source: nil,
      doc: nil,
      signature: nil,
      is_protocol: false,
      native_module: nil,
      class_modifiers: [],
      class_native: false,
      source_origin: nil,
      package: nil,
      new: false
    }
  end

  describe "@class_modals_events coverage (BT-3301 pattern)" do
    test "WorkspaceLive's @class_modals_events IS ClassModals's canonical list, not a copy" do
      assert WorkspaceLive.class_modals_events() == ClassModals.__class_modals_events__()
    end

    test "every event WorkspaceLive delegates to ClassModals resolves to an implemented clause" do
      tabs = [
        method_tab("method:Counter:instance:increment", "Counter", "increment"),
        def_tab("def:Counter", "Counter")
      ]

      socket =
        base_socket(%{
          tabs: tabs,
          active_tab: "method:Counter:instance:increment",
          rename_open: true,
          rename_kind: :class,
          rename_class: "Counter"
        })

      params_by_event = %{
        "remove_method" => %{},
        "remove_class" => %{},
        "open_rename" => %{},
        "close_rename" => %{},
        "rename_submit" => %{"new_name" => "Accumulator"},
        "new_method" => %{"class" => "Counter"},
        "toggle_new_class" => %{},
        "close_new_class" => %{},
        "new_class" => %{"name" => "Greeter", "superclass" => "Object"}
      }

      for event <- ClassModals.__class_modals_events__() do
        params = Map.fetch!(params_by_event, event)
        result = ClassModals.handle_event(event, params, socket)

        assert match?({:noreply, %Phoenix.LiveView.Socket{}}, result),
               "ClassModals.handle_event/3 has no clause for #{inspect(event)} (or it crashed)"
      end
    end

    test "no handle_event/3 clause head names an event missing from the canonical list" do
      source =
        Path.expand("../../lib/bt_attach_web/live/class_modals.ex", __DIR__) |> File.read!()

      clause_names =
        ~r/def handle_event\("([a-z0-9_]+)"/
        |> Regex.scan(source)
        |> Enum.map(fn [_, name] -> name end)
        |> MapSet.new()

      assert clause_names == MapSet.new(ClassModals.__class_modals_events__())
    end
  end

  describe "New Class modal validation (BT-2293, BT-2645)" do
    test "toggle_new_class opens the modal with clean defaults" do
      socket = base_socket(%{new_class_error: "stale"})

      {:noreply, socket} = ClassModals.handle_event("toggle_new_class", %{}, socket)

      assert socket.assigns.new_class_open == true
      assert socket.assigns.new_class_error == nil
      assert socket.assigns.new_class_name == ""
      assert socket.assigns.new_class_super == "Object"
    end

    test "toggle_new_class closes an already-open modal" do
      socket = base_socket(%{new_class_open: true})

      {:noreply, socket} = ClassModals.handle_event("toggle_new_class", %{}, socket)

      assert socket.assigns.new_class_open == false
    end

    test "close_new_class discards the in-flight fields" do
      socket = base_socket(%{new_class_open: true, new_class_error: "boom"})

      {:noreply, socket} = ClassModals.handle_event("close_new_class", %{}, socket)

      assert socket.assigns.new_class_open == false
      assert socket.assigns.new_class_error == nil
    end

    test "an empty class name is rejected with an in-modal error" do
      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => ""}, base_socket())

      assert socket.assigns.new_class_open == true
      assert socket.assigns.new_class_error == "Enter a class name to create a class."
    end

    test "a non-PascalCase class name is rejected" do
      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => "greeter"}, base_socket())

      assert socket.assigns.new_class_error =~ "PascalCase"
      # The in-flight value is preserved so the re-rendered modal shows it.
      assert socket.assigns.new_class_name == "greeter"
    end

    test "a duplicate class name is rejected" do
      socket = base_socket(%{browser_classes: [%{"name" => "Greeter"}]})

      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => "Greeter"}, socket)

      assert socket.assigns.new_class_error == "A class named Greeter already exists."
    end

    test "an invalid superclass is rejected even when the class name is valid" do
      {:noreply, socket} =
        ClassModals.handle_event(
          "new_class",
          %{"name" => "Greeter", "superclass" => "not valid!"},
          base_socket()
        )

      assert socket.assigns.new_class_error =~ "Superclass must be a class name"
    end

    test "a valid submission creates the class, opens its definition tab, and closes the modal" do
      socket = base_socket(%{new_class_open: true})

      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => "Greeter"}, socket)

      assert socket.assigns.new_class_open == false
      assert socket.assigns.new_class_error == nil
      assert socket.assigns.active_tab == "def:Greeter"
      assert socket.assigns.selected_class == "Greeter"
      assert socket.assigns.save_result =~ "Created new class"
    end

    test "a new class's warnings go in the warning notice, not in the success line" do
      StubWorkspaceClient.put_save_warnings(["Unused variable x"])

      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => "Greeter"}, base_socket())

      refute socket.assigns.save_result =~ "Unused"
      assert socket.assigns.reload_warning == "Warning: Unused variable x"
    end

    test "a blank superclass falls back to Object" do
      socket = base_socket()

      {:noreply, socket} =
        ClassModals.handle_event(
          "new_class",
          %{"name" => "Greeter", "superclass" => "  "},
          socket
        )

      assert socket.assigns.new_class_error == nil
      assert socket.assigns.active_tab == "def:Greeter"
    end

    test "a malformed payload (missing name) surfaces a validation error rather than crashing" do
      {:noreply, socket} = ClassModals.handle_event("new_class", %{}, base_socket())

      assert socket.assigns.new_class_error == "Invalid new-class form payload."
    end
  end

  describe "new_method (\"Add a method…\")" do
    test "opens a blank method tab for the given class on the current browser side" do
      socket = base_socket(%{browser_side: "instance"})

      {:noreply, socket} =
        ClassModals.handle_event("new_method", %{"class" => "Counter"}, socket)

      assert [%{kind: :method, class: "Counter", side: "instance", new: true}] =
               socket.assigns.tabs
    end

    test "a non-owner (Observer) click is a no-op" do
      socket = base_socket(%{role: :observer})

      assert {:noreply, ^socket} =
               ClassModals.handle_event("new_method", %{"class" => "Counter"}, socket)
    end

    test "a malformed payload (empty class) is a no-op" do
      socket = base_socket()

      assert {:noreply, ^socket} =
               ClassModals.handle_event("new_method", %{"class" => ""}, socket)
    end
  end

  describe "Remove Method (ADR 0112 Phase 4, BT-3189)" do
    test "removes the active method's selector and closes its tab" do
      forbid_eval()
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:instance:increment"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.tabs == []
      assert socket.assigns.save_result =~ "Removed increment from Counter"
      # BT-5728: the `remove-method` op with the names as params, not `eval`.
      assert {:remove_method, "Counter", "increment", "instance"} in calls()
    end

    test "a class-side method tab removes the class-side method" do
      forbid_eval()
      tabs = [method_tab("method:Counter:class:make", "Counter", "make", side: "class")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:class:make"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_result =~ "Removed make from Counter class"
      assert {:remove_method, "Counter", "make", "class"} in calls()
    end

    test "a ChangeLog warning is shown beside the success" do
      Application.put_env(:bt_attach, :workspace_client, RefactorWarningClient)
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:instance:increment"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_result =~ "Removed increment from Counter — not recorded"
    end

    test "a brand-new (unsaved) method tab has nothing to remove" do
      tabs = [method_tab("method:new:1", "Counter", nil, new: true)]
      socket = base_socket(%{tabs: tabs, active_tab: "method:new:1"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_error =~ "hasn't been saved yet"
    end

    test "a crafted event against a non-method tab is a graceful no-op" do
      tabs = [def_tab("def:Counter", "Counter")]
      socket = base_socket(%{tabs: tabs, active_tab: "def:Counter"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_error == "Open an existing method to remove it."
    end

    test "a non-owner (Observer) click is a no-op" do
      socket = base_socket(%{role: :observer})

      assert {:noreply, ^socket} = ClassModals.handle_event("remove_method", %{}, socket)
    end
  end

  describe "Remove Class (ADR 0113 Phase 4, BT-3210)" do
    test "removes the active class-definition tab's class and closes it" do
      forbid_eval()
      tabs = [def_tab("def:Counter", "Counter")]
      socket = base_socket(%{tabs: tabs, active_tab: "def:Counter"})

      {:noreply, socket} = ClassModals.handle_event("remove_class", %{}, socket)

      assert socket.assigns.tabs == []
      assert socket.assigns.save_result =~ "Removed Counter from memory"
      assert {:remove_class, "Counter"} in calls()
    end

    test "a crafted event against a non-def tab is a graceful no-op" do
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:instance:increment"})

      {:noreply, socket} = ClassModals.handle_event("remove_class", %{}, socket)

      assert socket.assigns.save_error == "Open a class definition to remove it."
    end

    test "a non-owner (Observer) click is a no-op" do
      socket = base_socket(%{role: :observer})

      assert {:noreply, ^socket} = ClassModals.handle_event("remove_class", %{}, socket)
    end
  end

  describe "Rename modal open/close (ADR 0114 Phase 5, BT-3277)" do
    test "opening against a :def tab targets a class rename, pre-filled with the current name" do
      tabs = [def_tab("def:Counter", "Counter")]
      socket = base_socket(%{tabs: tabs, active_tab: "def:Counter"})

      {:noreply, socket} = ClassModals.handle_event("open_rename", %{}, socket)

      assert socket.assigns.rename_open == true
      assert socket.assigns.rename_kind == :class
      assert socket.assigns.rename_class == "Counter"
      assert socket.assigns.rename_new_name == "Counter"
    end

    test "opening against an existing :method tab targets a selector rename" do
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:instance:increment"})

      {:noreply, socket} = ClassModals.handle_event("open_rename", %{}, socket)

      assert socket.assigns.rename_kind == :method
      assert socket.assigns.rename_class == "Counter"
      assert socket.assigns.rename_old_selector == "increment"
      assert socket.assigns.rename_new_name == "increment"
    end

    test "opening against a brand-new (unsaved) method tab reports nothing to rename" do
      tabs = [method_tab("method:new:1", "Counter", nil, new: true)]
      socket = base_socket(%{tabs: tabs, active_tab: "method:new:1"})

      {:noreply, socket} = ClassModals.handle_event("open_rename", %{}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.save_error =~ "hasn't been saved yet"
    end

    test "opening with an empty tab strip reports nothing to rename" do
      {:noreply, socket} = ClassModals.handle_event("open_rename", %{}, base_socket())

      assert socket.assigns.save_error =~ "Open a class definition or an existing method"
    end

    test "a non-owner (Observer) open is a no-op" do
      socket = base_socket(%{role: :observer})

      assert {:noreply, ^socket} = ClassModals.handle_event("open_rename", %{}, socket)
    end

    test "close_rename dismisses without renaming anything" do
      socket = base_socket(%{rename_open: true, rename_error: "stale"})

      {:noreply, socket} = ClassModals.handle_event("close_rename", %{}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.rename_error == nil
    end
  end

  describe "rename_submit validation (ADR 0114 Phase 5, BT-3277)" do
    test "an empty new class name is rejected, keeping the modal open" do
      socket =
        base_socket(%{rename_open: true, rename_kind: :class, rename_class: "Counter"})

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => ""}, socket)

      assert socket.assigns.rename_open == true
      assert socket.assigns.rename_error == "Enter a new class name."
    end

    test "a non-PascalCase new class name is rejected" do
      socket =
        base_socket(%{rename_open: true, rename_kind: :class, rename_class: "Counter"})

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "accumulator"}, socket)

      assert socket.assigns.rename_error =~ "PascalCase"
    end

    test "a duplicate new class name is rejected" do
      socket =
        base_socket(%{
          rename_open: true,
          rename_kind: :class,
          rename_class: "Counter",
          browser_classes: [%{"name" => "Accumulator"}]
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Accumulator"}, socket)

      assert socket.assigns.rename_error == "A class named Accumulator already exists."
    end

    test "a valid class rename closes the modal and reports success" do
      forbid_eval()
      tabs = [def_tab("def:Counter", "Counter")]

      socket =
        base_socket(%{
          tabs: tabs,
          active_tab: "def:Counter",
          rename_open: true,
          rename_kind: :class,
          rename_class: "Counter",
          selected_class: "Counter"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Accumulator"}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.rename_error == nil
      assert socket.assigns.save_result =~ "Renamed Counter to Accumulator"
      # The stale-named tab was closed and the renamed class's definition
      # tab opened in its place.
      assert socket.assigns.active_tab == "def:Accumulator"
      assert socket.assigns.selected_class == "Accumulator"
      assert {:rename_class, "Counter", "Accumulator"} in calls()
    end

    test "an empty new selector is rejected for a method rename" do
      socket =
        base_socket(%{
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => ""}, socket)

      assert socket.assigns.rename_error == "Enter a new selector."
    end

    # BT-5728: the new selector is an op param, not text spliced after `#` in an
    # `eval` expression, so it is not screened by a character denylist. `\\` is
    # a binary selector character the old denylist refused outright; and text
    # that would have been a second statement is only ever a name.
    test "a new selector reaches the rename op as a value, unscreened" do
      forbid_eval()

      for new_name <- ["\\", "increment to: #evil"] do
        socket =
          base_socket(%{
            rename_open: true,
            rename_kind: :method,
            rename_class: "Counter",
            rename_side: "instance",
            rename_old_selector: "-"
          })

        {:noreply, socket} =
          ClassModals.handle_event("rename_submit", %{"new_name" => new_name}, socket)

        assert socket.assigns.rename_error == nil
        assert {:rename_method, "Counter", "-", new_name, "instance"} in calls()
      end
    end

    test "a class-side method rename sends side class" do
      forbid_eval()

      socket =
        base_socket(%{
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "class",
          rename_old_selector: "make"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "build"}, socket)

      assert socket.assigns.save_result =~ "Renamed Counter class make to build"
      assert {:rename_method, "Counter", "make", "build", "class"} in calls()
    end

    test "a valid method rename closes the modal, closes the stale tab, and reports success" do
      forbid_eval()
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]

      socket =
        base_socket(%{
          tabs: tabs,
          active_tab: "method:Counter:instance:increment",
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "incrementBy"}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.save_result =~ "Renamed Counter increment to incrementBy"
      assert socket.assigns.tabs == []
    end

    test "no session (attach failed) reports 'not attached' rather than crashing" do
      socket =
        base_socket(%{
          session_pid: nil,
          rename_open: true,
          rename_kind: :class,
          rename_class: "Counter"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Accumulator"}, socket)

      assert socket.assigns.rename_error == "not attached to workspace"
    end

    test "a non-owner (Observer) submit is a no-op" do
      socket = base_socket(%{role: :observer, rename_open: true})

      assert {:noreply, ^socket} =
               ClassModals.handle_event("rename_submit", %{"new_name" => "X"}, socket)
    end

    test "a malformed payload (missing new_name) is a no-op" do
      socket = base_socket(%{rename_open: true})

      assert {:noreply, ^socket} = ClassModals.handle_event("rename_submit", %{}, socket)
    end
  end

  describe "valid_class_name?/1 (shared with BtAttachWeb.Live.Dock's flush_destructive/3)" do
    test "accepts a bare PascalCase identifier" do
      assert ClassModals.valid_class_name?("Greeter")
      assert ClassModals.valid_class_name?("HTTPServer")
    end

    test "rejects lowercase, empty, and injection-shaped input" do
      refute ClassModals.valid_class_name?("greeter")
      refute ClassModals.valid_class_name?("")
      refute ClassModals.valid_class_name?("Foo. Session current clear")
    end
  end

  # ── dispatch error branches (BT-3311) ───────────────────────────────────
  #
  # `remove_method`/`remove_class`/`open_rename`/`rename_submit` all gate on
  # `socket.assigns.role` in their own `handle_event/3` clause head (unlike
  # e.g. `MethodEditor`'s `save_method`), so a non-owner role never reaches
  # `Facade.dispatch/3` here at all — an RBAC-denial trick can't reach these
  # branches. Instead each one is driven by a genuine dispatch failure: no
  # session pid, or a one-off workspace client whose op refuses (BT-5728).
  describe "Remove Method dispatch error branches" do
    test "reports 'not attached to workspace' when there is no session pid" do
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]

      socket =
        base_socket(%{
          tabs: tabs,
          active_tab: "method:Counter:instance:increment",
          session_pid: nil
        })

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_error == "not attached to workspace"
    end

    test "renders the op's structured error" do
      Application.put_env(:bt_attach, :workspace_client, RefactorErrorClient)
      tabs = [method_tab("method:Counter:instance:increment", "Counter", "increment")]
      socket = base_socket(%{tabs: tabs, active_tab: "method:Counter:instance:increment"})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)

      assert socket.assigns.save_error == BtAttach.Workspace.render_error(:selector_not_found)
    end
  end

  describe "Remove Class dispatch error branches" do
    test "reports 'not attached to workspace' when there is no session pid" do
      tabs = [def_tab("def:Counter", "Counter")]
      socket = base_socket(%{tabs: tabs, active_tab: "def:Counter", session_pid: nil})

      {:noreply, socket} = ClassModals.handle_event("remove_class", %{}, socket)

      assert socket.assigns.save_error == "not attached to workspace"
    end

    test "renders the op's structured error" do
      Application.put_env(:bt_attach, :workspace_client, RefactorErrorClient)
      tabs = [def_tab("def:Counter", "Counter")]
      socket = base_socket(%{tabs: tabs, active_tab: "def:Counter"})

      {:noreply, socket} = ClassModals.handle_event("remove_class", %{}, socket)

      assert socket.assigns.save_error == BtAttach.Workspace.render_error(:selector_not_found)
    end
  end

  describe "rename_submit with no rename kind in flight" do
    test "is a graceful no-op that just closes the modal" do
      # `rename_kind` defaults to `nil` in `base_socket/1` — a modal opened
      # without a captured target (shouldn't happen via `open_rename/1`, but
      # kept explicit rather than assumed, mirroring `close_active_tab_if/2`'s
      # own defensive-but-real catch-all below).
      socket = base_socket(%{rename_open: true, rename_error: "stale"})

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Whatever"}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.rename_error == nil
    end
  end

  describe "class rename: unrelated tree selection + dispatch errors" do
    test "leaves an unrelated System Browser tree selection untouched" do
      tabs = [def_tab("def:Counter", "Counter")]

      socket =
        base_socket(%{
          tabs: tabs,
          active_tab: "def:Counter",
          rename_open: true,
          rename_kind: :class,
          rename_class: "Counter",
          selected_class: "SomethingElse"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Accumulator"}, socket)

      assert socket.assigns.rename_open == false
      # The tree's selection was on an unrelated class, so the rename doesn't
      # follow it (only a selection on the renamed class itself — or none —
      # would move).
      assert socket.assigns.selected_class == "SomethingElse"
    end

    test "renders the op's structured error" do
      Application.put_env(:bt_attach, :workspace_client, RefactorErrorClient)

      socket =
        base_socket(%{rename_open: true, rename_kind: :class, rename_class: "Counter"})

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "Accumulator"}, socket)

      assert socket.assigns.rename_open == true
      assert socket.assigns.rename_error == BtAttach.Workspace.render_error(:selector_not_found)
    end
  end

  describe "method rename: no session, no active tab, and dispatch errors" do
    test "reports 'not attached to workspace' when there is no session pid" do
      socket =
        base_socket(%{
          session_pid: nil,
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "incrementBy"}, socket)

      assert socket.assigns.rename_open == true
      assert socket.assigns.rename_error == "not attached to workspace"
    end

    test "renders the op's structured error" do
      Application.put_env(:bt_attach, :workspace_client, RefactorErrorClient)

      socket =
        base_socket(%{
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "incrementBy"}, socket)

      assert socket.assigns.rename_open == true
      assert socket.assigns.rename_error == BtAttach.Workspace.render_error(:selector_not_found)
    end

    test "a successful rename with no active tab leaves the (empty) tab strip untouched" do
      # `close_active_tab_if/2`'s own catch-all (BT-3311): `open_rename/1`
      # always targets the active tab, so this path isn't reachable through
      # the modal's own open flow — kept explicit rather than assumed, same
      # as the comment on `close_active_tab_if/2` itself.
      socket =
        base_socket(%{
          active_tab: nil,
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment"
        })

      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => "incrementBy"}, socket)

      assert socket.assigns.rename_open == false
      assert socket.assigns.tabs == []
      assert socket.assigns.save_result =~ "Renamed Counter increment to incrementBy"
    end
  end

  describe "New Class modal dispatch error (BT-3311)" do
    test "a failed create keeps the modal open with an in-modal facade error" do
      Application.put_env(:bt_attach, :workspace_client, NewClassErrorClient)

      {:noreply, socket} =
        ClassModals.handle_event("new_class", %{"name" => "Greeter"}, base_socket())

      assert socket.assigns.new_class_open == true
      assert socket.assigns.new_class_name == "Greeter"
      assert socket.assigns.new_class_error == BtAttach.Workspace.render_error(:disk_full)
    end
  end

  # ── BT-5189: queued internal evals ──────────────────────────────────────────
  #
  # `eval_running: true` stands in for a long user eval already running in the
  # session: every internal eval submitted meanwhile waits in the dock's queue.

  describe "queued renames and removals (BT-5189)" do
    alias BtAttachWeb.Live.Dock

    defp queued_rename_socket(overrides \\ %{}) do
      base_socket(
        Map.merge(
          %{
            tabs: [def_tab("def:Counter", "Counter")],
            active_tab: "def:Counter",
            rename_open: true,
            rename_kind: :class,
            rename_class: "Counter",
            selected_class: "Counter",
            eval_running: true
          },
          overrides
        )
      )
    end

    defp submit_rename(socket, name) do
      {:noreply, socket} =
        ClassModals.handle_event("rename_submit", %{"new_name" => name}, socket)

      socket
    end

    defp queued_job(socket) do
      [{job, _pid, _code}] = socket.assigns.eval_queue
      job
    end

    test "a second submit while the rename is queued is ignored, and the rename is pending" do
      socket = queued_rename_socket() |> submit_rename("Accumulator")

      assert length(socket.assigns.eval_queue) == 1
      assert Dock.eval_pending?(socket, ClassModals.rename_key())

      socket = submit_rename(socket, "Accumulator")
      assert length(socket.assigns.eval_queue) == 1
    end

    test "reopening the modal while a rename is pending does not retarget it" do
      socket =
        queued_rename_socket()
        |> submit_rename("Accumulator")
        |> assign_assigns(
          rename_open: false,
          tabs: [def_tab("def:Other", "Other")],
          active_tab: "def:Other"
        )

      {:noreply, socket} = ClassModals.handle_event("open_rename", %{}, socket)
      assert socket.assigns.rename_open
      assert socket.assigns.rename_class == "Counter"
    end

    test "Stop drops the queued rename and re-opens its modal with the reason" do
      socket = queued_rename_socket() |> submit_rename("Accumulator")
      socket = Phoenix.Component.assign(socket, rename_open: false)

      {:noreply, socket} = Dock.handle_event("eval_interrupt", %{}, socket)

      assert socket.assigns.eval_queue == []
      assert socket.assigns.rename_open
      assert socket.assigns.rename_new_name == "Accumulator"
      assert socket.assigns.rename_error =~ "The rename did not complete: Stopped before it ran."
      refute Dock.eval_pending?(socket, ClassModals.rename_key())
      # Stop also says what it cancelled, in the dock.
      assert socket.assigns.eval_notice =~ "1 waiting evaluation was cancelled"
    end

    test "a rename refused at submit (workspace lost) reports in the modal" do
      socket =
        queued_rename_socket(%{eval_running: false, workspace_lost: :killed})
        |> submit_rename("Accumulator")

      assert socket.assigns.rename_open
      assert socket.assigns.rename_error =~ "The workspace connection was lost"
      refute Dock.eval_pending?(socket, ClassModals.rename_key())
    end

    test "a finished class rename does not pull focus after the user moved to another tab" do
      other = method_tab("method:Other:instance:foo", "Other", "foo")

      socket =
        queued_rename_socket(%{tabs: [def_tab("def:Counter", "Counter"), other]})
        |> submit_rename("Accumulator")

      job = queued_job(socket)
      socket = assign_assigns(socket, active_tab: other.id)
      socket = job.fold.(socket, {:ok, []})

      assert socket.assigns.active_tab == other.id
      refute Enum.any?(socket.assigns.tabs, &(&1.id == "def:Counter"))
      assert socket.assigns.save_result =~ "Renamed Counter to Accumulator"
    end

    test "a finished method rename closes the renamed method's tab, not whichever is active" do
      renamed = method_tab("method:Counter:instance:increment", "Counter", "increment")
      other = method_tab("method:Counter:instance:reset", "Counter", "reset")

      socket =
        base_socket(%{
          tabs: [renamed, other],
          active_tab: renamed.id,
          rename_open: true,
          rename_kind: :method,
          rename_class: "Counter",
          rename_side: "instance",
          rename_old_selector: "increment",
          eval_running: true
        })
        |> submit_rename("incrementBy")

      job = queued_job(socket)
      socket = assign_assigns(socket, active_tab: other.id)
      socket = job.fold.(socket, {:ok, []})

      assert Enum.map(socket.assigns.tabs, & &1.id) == [other.id]
    end

    test "a second Remove Method while the first is queued is ignored; Stop reports it" do
      tab = method_tab("method:Counter:instance:increment", "Counter", "increment")
      socket = base_socket(%{tabs: [tab], active_tab: tab.id, eval_running: true})

      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)
      {:noreply, socket} = ClassModals.handle_event("remove_method", %{}, socket)
      assert length(socket.assigns.eval_queue) == 1
      assert Dock.eval_pending?(socket, ClassModals.remove_key(tab))

      {:noreply, socket} = Dock.handle_event("eval_interrupt", %{}, socket)
      assert socket.assigns.save_error =~ "Remove increment from Counter did not complete"
      refute Dock.eval_pending?(socket, ClassModals.remove_key(tab))
    end
  end

  defp assign_assigns(socket, kw), do: Phoenix.Component.assign(socket, kw)
end
