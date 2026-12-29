# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.WorkspaceGitRevertRefreshTest do
  @moduledoc """
  Integration tests for BT-2598: a content-mutating git op (revert) must
  propagate to the live image and to open editor windows, not just the git
  panel. Driven through the full LiveView stack against the fully-stubbed
  workspace client (`StubWorkspaceClient`). No `:workspace` tag, so this runs in
  the bare `mix test` lane.

  Covers the four acceptance criteria:

    * AC1 — `subscribe_classes` is wired at mount (the class-lifecycle push the
      window refresh rides).
    * AC2 — a git revert reloads the affected module from disk into the image
      (`reload_file` is invoked).
    * AC3 — after a revert, an open method-editor tab for the affected class
      shows the reverted (disk) content without a manual refresh.
    * AC4 — a revert of a file with pending unflushed ChangeLog edits is blocked
      with a clear warning (live work not silently discarded).
    * AC5 — a `ClassLoaded` push refreshes open windows + the browser on any
      source change (a flush from another session, an external edit reload).
  """
  use BtAttachWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias BtAttachWeb.StubWorkspaceClient

  setup do
    Application.put_env(:bt_attach, :workspace_client, StubWorkspaceClient)

    Application.put_env(:bt_attach, :oidc, %{
      issuer: "https://idp",
      client_id: "id",
      redirect_uri: "https://ide/callback",
      groups_claim: "groups",
      client_secret: "x",
      roles: %{"owner" => ["beamtalk-owners"], "observer" => ["beamtalk-observers"]}
    })

    Application.put_env(:bt_attach, :session_ttl_secs, 3600)

    on_exit(fn ->
      Application.delete_env(:bt_attach, :workspace_client)
      Application.delete_env(:bt_attach, :oidc)
      Application.delete_env(:bt_attach, :session_ttl_secs)
      StubWorkspaceClient.stop_state(2_000)
    end)

    {:ok, _} = StubWorkspaceClient.start_state()

    :ok
  end

  defp owner_conn(conn) do
    Plug.Test.init_test_session(conn, %{
      "bt_user" => %{"sub" => "alice", "groups" => ["beamtalk-owners"]},
      "bt_logged_in_at" => System.system_time(:second),
      "live_socket_id" => "bt_session:#{System.unique_integer([:positive])}"
    })
  end

  defp eventually(fun), do: eventually(fun, 20)
  defp eventually(fun, 0), do: fun.()

  defp eventually(fun, retries) do
    if fun.() do
      true
    else
      Process.sleep(50)
      eventually(fun, retries - 1)
    end
  end

  # Open the Counter#increment method as an editable tab via the System Browser
  # select event — the same path a browser click drives. The stub serves the
  # method's image source for the tab.
  defp open_increment_tab(view) do
    render_hook(view, "browser_select_method", %{
      "class" => "Counter",
      "side" => "instance",
      "selector" => "increment"
    })
  end

  describe "AC1: subscribe_classes wired at mount" do
    test "the cockpit subscribes to the classes push stream on connect", %{conn: conn} do
      {:ok, _view, _html} = live(owner_conn(conn), "/old-screens")

      assert eventually(fn ->
               Enum.any?(StubWorkspaceClient.calls(), &(elem(&1, 0) == :subscribe_classes))
             end)
    end
  end

  describe "AC2/AC3: git revert reloads the image and refreshes open windows" do
    test "a revert invokes reload_file for the reverted path", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")
      StubWorkspaceClient.clear_calls()

      render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn ->
               Enum.any?(
                 StubWorkspaceClient.calls(),
                 &match?({:reload_file, "src/counter.bt"}, &1)
               )
             end)

      # The working-tree revert itself still happened (the git op ran).
      assert Enum.any?(
               StubWorkspaceClient.calls(),
               &match?({:git_revert_file, "src/counter.bt"}, &1)
             )
    end

    test "an open clean method tab is re-read after a revert (no manual refresh)", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Open the increment tab — clean, image == disk, so no "unflushed" badge.
      html = open_increment_tab(view)
      refute html =~ "unflushed"

      # An image that differs from disk (disk changed under it) — distinct from an
      # unflushed in-memory edit, so the revert is NOT blocked. Re-open so the tab
      # carries the "unflushed" (image-differs-from-disk) badge.
      StubWorkspaceClient.seed_disk_differs("Counter", "increment")
      html = open_increment_tab(view)
      assert html =~ "unflushed"

      # Revert the file. The stub's `reload_file` resets the image to disk (clears
      # the divergence), and the revert's refresh re-reads the OPEN tab without a
      # manual re-open — so the "unflushed" badge clears on its own.
      render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn -> not (render(view) =~ "unflushed") end)

      # And the reload actually ran (image == disk after revert).
      assert Enum.any?(
               StubWorkspaceClient.calls(),
               &match?({:reload_file, "src/counter.bt"}, &1)
             )
    end

    test "a revert whose reload fails still reverts and surfaces a note", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # The working tree reverts, but reloading the file into the image fails
      # (e.g. the reverted HEAD body has a compile error). The git op still ran;
      # the panel surfaces a clear note rather than silently leaving image != disk.
      StubWorkspaceClient.set_reload_file({:error, "boom"})

      html = render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn -> render(view) =~ "reload failed" end)
      assert html =~ "reload failed" or render(view) =~ "reload failed"

      assert Enum.any?(
               StubWorkspaceClient.calls(),
               &match?({:git_revert_file, "src/counter.bt"}, &1)
             )
    end
  end

  describe "BT-5776: reload warnings" do
    test "a revert whose reload warns surfaces the warning", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      StubWorkspaceClient.set_reload_file(
        {:ok, ["Counter"],
         ["Loaded, but Counter kept the old provisions of Greeting:\n  - Counter: clash"]}
      )

      render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn -> render(view) =~ "kept the old provisions of Greeting" end)

      # BT-5849: a warning notice that keeps its lines, not an error.
      html = render(view)
      assert html =~ ~r/io-block warn">\s*<span class="io-block-msg multiline">[^<]*kept the old/
      refute html =~ ~r/io-block err">\s*<span[^>]*>[^<]*kept the old/
    end
  end

  describe "AC4: pending-edit guard" do
    test "a revert is blocked when the file has unflushed in-memory edits", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # `PendingFile.touched?/3` (Dock) maps the pending class to a file via
      # `browser_classes`, so this guard needs the mount-load class tree too.
      render_async(view, 2_000)

      # Save a method on Counter (src/counter.bt) → a pending ChangeLog entry.
      render_hook(view, "save_method", %{
        "class" => "Counter",
        "selector" => "increment",
        "source" => "increment => self.value := self.value + 7"
      })

      StubWorkspaceClient.clear_calls()

      # Reverting that file must be blocked, with a clear warning — and NO git
      # revert nor reload may run (live work is not silently discarded).
      html = render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert html =~ "unflushed in-memory edits"
      assert html =~ "Flush"

      refute Enum.any?(StubWorkspaceClient.calls(), &(elem(&1, 0) == :git_revert_file))
      refute Enum.any?(StubWorkspaceClient.calls(), &(elem(&1, 0) == :reload_file))
    end

    test "a revert of a clean (no pending edits) file proceeds", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")
      StubWorkspaceClient.clear_calls()

      # No pending edits for subprocess → the revert runs.
      render_hook(view, "git_revert", %{"path" => "src/subprocess.bt"})

      assert eventually(fn ->
               Enum.any?(StubWorkspaceClient.calls(), &(elem(&1, 0) == :git_revert_file))
             end)
    end
  end

  describe "BT-2655: revert updates the open editor BODY in place (no reopen)" do
    test "an open method tab's editor body reflects the reverted source", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # The in-image method body diverges from disk (a `>>` recompile / external
      # edit reloaded into the image). Use `seed_disk_differs/2` (not `seed_change`)
      # so we model image≠disk WITHOUT a saved-but-unflushed ChangeLog entry — the
      # latter would trip `PendingFile.touched?` and block the revert, testing
      # the wrong path.
      StubWorkspaceClient.seed_disk_differs("Counter", "increment")

      StubWorkspaceClient.update_compiled_source(
        "Counter",
        "increment",
        "increment => self.value := self.value + 99"
      )

      html = open_increment_tab(view)
      assert html =~ "self.value := self.value + 99"

      # Revert the file. The reload resets the image to disk (drops the override),
      # and the revert re-reads the OPEN tab body in place + re-keys the editor — so
      # the editor shows the reverted on-disk source WITHOUT a close/reopen.
      render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn -> render(view) =~ "self.value := self.value + 1" end)
      refute render(view) =~ "self.value := self.value + 99"
    end

    test "an open class-definition tab's editor body reflects the reverted header", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # The in-image class skeleton diverges from the on-disk skeleton (a header
      # recompile: a renamed superclass / changed state). Seed it BEFORE opening so
      # the def tab's editable buffer is seeded with the diverged image body.
      StubWorkspaceClient.seed_class_definition(
        "Counter",
        "Object subclass: Counter\n  state: total :: Integer = 0"
      )

      html = render_hook(view, "browser_open_definition", %{"class" => "Counter"})
      assert html =~ "state: total :: Integer = 0"

      # Revert the file. `reload_file` drops the in-image definition override (image
      # == disk), and the revert re-reads the open :def tab's editable definition
      # buffer in place — so the editor shows the reverted on-disk skeleton WITHOUT a
      # close/reopen. (The generic push refresh deliberately leaves the :def buffer
      # untouched; a revert is the safe exception — BT-2655.)
      render_hook(view, "git_revert", %{"path" => "src/counter.bt"})

      assert eventually(fn -> render(view) =~ "Object subclass: Counter" end)
      refute render(view) =~ "state: total :: Integer = 0"
    end

    test "an unrelated open tab is NOT disturbed by a revert of a different file", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Open Counter#increment and keep it focused.
      html = open_increment_tab(view)
      assert html =~ "self.value := self.value + 1"

      # Revert a DIFFERENT file (subprocess.bt). The Counter tab must be untouched —
      # its body still renders the unchanged Counter source.
      render_hook(view, "git_revert", %{"path" => "src/subprocess.bt"})

      assert eventually(fn ->
               Enum.any?(
                 StubWorkspaceClient.calls(),
                 &match?({:reload_file, "src/subprocess.bt"}, &1)
               )
             end)

      assert render(view) =~ "self.value := self.value + 1"
    end

    # BT-2588 (review-bot Blocker): `git_revert_event/2` calls `resync_active_tab/2`
    # TWICE in one synchronous pipeline (`reload_reverted_def_buffers/2`, then
    # `refresh_after_source_change/1`). `resync_active_tab/2` reads (but must NOT
    # clear) the one-shot `:save_echo_pending` flag `compile_clean/3` arms on a
    # save — clearing it there let the FIRST of the two calls spend it, so the
    # SECOND (whichever actually decides the rendered state) always saw it unset
    # and wiped the just-shown "Saved …" banner via the banner-clearing
    # `sync_active/2` — even for a revert of a file completely unrelated to the
    # just-saved tab. Reproduces deterministically with no timing/sleep needed:
    # the flag is set synchronously by the save and would be wrongly consumed
    # synchronously by the very next `git_revert` event, well within the real
    # `:do_source_refresh` debounce window.
    test "reverting an unrelated file does not wipe a just-shown save banner", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      html = open_increment_tab(view)
      refute html =~ "unflushed"

      save_html =
        render_hook(view, "save_method", %{
          "tab" => "method:Counter:instance:increment",
          "class" => "Counter",
          "selector" => "increment",
          "source" => "increment => self.value := self.value + 7"
        })

      assert save_html =~ "Saved increment on Counter"

      # Revert a file with nothing to do with the tab that was just saved.
      revert_html = render_hook(view, "git_revert", %{"path" => "src/subprocess.bt"})

      assert revert_html =~ "Saved increment on Counter"
    end
  end

  describe "AC5: class-change push refreshes open windows + browser" do
    test "a ClassLoaded push re-reads an open clean method tab", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # Open the tab while the image matches disk — no badge.
      html = open_increment_tab(view)
      refute html =~ "unflushed"

      # An out-of-band image change lands AFTER the tab is open (another session's
      # patch, an external edit reloaded): the served method now differs from disk.
      # The class-lifecycle push must re-read the open clean tab so its badge
      # appears WITHOUT the user re-focusing the tab.
      StubWorkspaceClient.seed_disk_differs("Counter", "increment")

      send(view.pid, {:beamtalk_announcement, make_ref(), :ClassLoaded, :handler, %{}})

      assert eventually(fn -> render(view) =~ "unflushed" end)
    end

    test "a save's own push keeps its message and warnings, though the text comes back formatted",
         %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")
      open_increment_tab(view)

      StubWorkspaceClient.put_save_warnings(["Unused variable `n`"])
      # No period at the end of a statement, and two spaces instead of four.
      StubWorkspaceClient.put_saved_source("increment =>\n  n := 1\n  self.value")

      save = fn ->
        render_hook(view, "save_method", %{
          "tab" => "method:Counter:instance:increment",
          "class" => "Counter",
          "selector" => "increment",
          "source" => "increment =>\n    n := 1.\n    self.value"
        })
      end

      save.()
      send(view.pid, :do_source_refresh)
      html = render(view)
      assert html =~ "Saved increment on Counter"
      assert html =~ "Warning: Unused variable `n`"

      # Someone else's change came in with it, here one that only adds a space.
      save.()
      other = "increment =>\n  n :=  1\n  self.value"
      StubWorkspaceClient.update_compiled_source("Counter", "increment", other)
      send(view.pid, :do_source_refresh)
      html = render(view)
      refute html =~ "Saved increment on Counter"
      refute html =~ "Unused variable"
    end

    test "a ClassRemoved push is handled without crashing the LiveView", %{conn: conn} do
      {:ok, view, _html} = live(owner_conn(conn), "/old-screens")

      # BT-3315: await the mount-time start_async(:mount_load, …) — otherwise this
      # races the class-tree/browser-classes load under scheduler load or --cover.
      render_async(view, 2_000)

      send(view.pid, {:beamtalk_announcement, make_ref(), :ClassRemoved, :handler, %{}})

      # The process survives and the refresh re-pulls the browser class list.
      assert eventually(fn -> Process.alive?(view.pid) end)
      assert render(view) =~ "Counter"
    end
  end
end
