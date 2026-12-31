# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.PermissionTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Permission

  @reading ["read_method"]

  defp decide(tool, mode, allowed \\ [], input \\ %{}) do
    request = %{"tool_name" => tool, "tool_input" => input}
    Permission.decide(request, mode, MapSet.new(allowed), @reading)
  end

  test "reading in the workspace is allowed, changing it is asked in Ask only" do
    for mode <- [:ask, :auto],
        do: assert(decide("mcp__beamtalk__read_method", mode) == :allow)

    assert decide("mcp__beamtalk__save_method", :ask) == {:ask, "save_method"}
    assert decide("mcp__beamtalk__save_method", :auto) == :allow
  end

  describe "files" do
    defp file(tool, kind, mode, may, allowed \\ []),
      do: file(tool, kind, mode, may, allowed, %{"path" => "a"})

    defp file(tool, kind, mode, may, allowed, input) do
      request = %{"tool_name" => "mcp__beamtalk__" <> tool, "tool_input" => input}
      request = if kind, do: Map.put(request, :file, kind), else: request
      Permission.decide(request, mode, MapSet.new(allowed), @reading, [], may)
    end

    test "a harmless one is like any other change" do
      ask = {:ask, "change_file"}

      for {may, in_ask, in_auto} <- [
            {%{}, ask, :allow},
            {%{"files" => :allow}, :allow, :allow},
            {%{"files" => :unknown}, ask, ask}
          ] do
        assert file("change_file", :harmless, :ask, may) == in_ask
        assert file("change_file", :harmless, :auto, may) == in_auto
        assert file("change_file", :harmless, :ask, may, ["change_file"]) == :allow
      end

      assert {:deny, _} = file("change_file", :harmless, :auto, %{"files" => :off})
    end

    test "a special one always asks, until its own key says otherwise" do
      for kind <- [:running_files, :beamtalk_toml] do
        key = to_string(kind)
        allowed = ["change_file", key]

        for mode <- [:ask, :auto, :wary],
            may <- [%{}, %{"files" => :allow}, %{key => :unknown}],
            do: assert(file("change_file", kind, mode, may, allowed) == {:ask, key})

        assert Permission.once?(key)

        # Then it is like any other file.
        may = %{key => :allow}
        assert file("change_file", kind, :ask, may) == {:ask, "change_file"}
        assert file("change_file", kind, :auto, may) == :allow
        assert file("change_file", kind, :ask, Map.put(may, "files", :allow)) == :allow

        for may <- [%{key => :off, "files" => :allow}, %{key => :allow, "files" => :off}] do
          assert {:deny, reason} = file("change_file", kind, :auto, may, allowed)
          assert Permission.refused?(reason)
          assert {:deny, _} = Permission.turned_off(%{tool: "change_file", file: kind}, may)
        end

        refute Permission.turned_off(%{tool: "change_file", file: :harmless}, %{key => :off})
      end

      refute Permission.once?("change_file")
      refute Permission.once?(:code)
    end

    test "without a word on what the file is, it is the strictest" do
      may = %{"files" => :allow}
      assert file("change_file", nil, :auto, may) == {:ask, "running_files"}
      assert {:deny, _} = file("read_file", nil, :auto, may)
    end

    test "closed files are refused, and reading any other is allowed" do
      for tool <- ~w(read_file change_file), mode <- [:ask, :auto] do
        all = Map.new(~w(files running_files), &{&1, :allow})
        assert {:deny, reason} = file(tool, :closed, mode, all, [tool])
        assert Permission.refused?(reason)
      end

      for kind <- [:harmless, :running_files, :beamtalk_toml],
          mode <- [:ask, :auto, :wary],
          do: assert(file("read_file", kind, mode, %{"files" => :off}) == :allow)
    end

    test "an input that the tool doesn't have is refused" do
      for tool <- ~w(read_file change_file) do
        input = %{"path" => "a", "force" => true}
        assert {:deny, reason} = file(tool, :harmless, :auto, %{}, [], input)
        assert reason =~ "force"
        assert {:deny, _} = file(tool, :harmless, :auto, %{}, [], "a")
      end
    end
  end

  describe "saving" do
    @waiting {:ok, %{kind: :save, changes: [%{what: "A » a"}], left: [], file: nil, permit: %{}}}

    defp flush(may, cases \\ [], over \\ %{}, mode \\ :auto) do
      request = %{
        "tool_name" => "mcp__beamtalk__flush",
        "tool_input" => %{},
        :operation => @waiting,
        :cases => cases
      }

      allowed = MapSet.new(~w(flush save code))
      Permission.decide(Map.merge(request, over), mode, allowed, ["flush"], [], may)
    end

    test "asks each time and in both modes, until the settings allow it" do
      for mode <- [:ask, :auto, :wary],
          may <- [%{}, %{"save" => :unknown}, %{"files" => :allow}],
          do: assert(flush(may, [], %{}, mode) == {:ask, "save"})

      for mode <- [:ask, :auto], do: assert(flush(%{"save" => :allow}, [], %{}, mode) == :allow)
      assert Permission.once?("save")
    end

    test "each of its cases asks and is refused by its own key, and the strictest counts" do
      for key <- ~w(removals others_changes) do
        assert flush(%{"save" => :allow}, [key]) == {:ask, "save"}
        assert flush(%{key => :allow}, [key]) == {:ask, "save"}
        assert flush(%{"save" => :allow, key => :allow}, [key]) == :allow
        # The key says nothing of a save without the case.
        assert flush(%{"save" => :allow, key => :off}) == :allow

        assert {:deny, reason} = flush(%{"save" => :allow, key => :off}, [key])
        assert Permission.refused?(reason)
        assert {:deny, _} = flush(%{"save" => :off, key => :allow}, [key])
      end

      both = ~w(removals others_changes)
      assert flush(%{"save" => :allow, "removals" => :allow}, both) == {:ask, "save"}
      off = %{"save" => :allow, "removals" => :allow, "others_changes" => :off}
      assert {:deny, _} = flush(off, both)
    end

    test "without the plan of the workspace, or with nothing to save, nobody is asked" do
      may = %{"save" => :allow}
      assert {:deny, _} = flush(may, [], %{operation: nil})
      assert flush(may, [], %{operation: {:error, "No."}}) == {:deny, "No."}

      assert {:deny, "Nothing was saved: nothing waits" <> _} =
               flush(may, [], %{operation: {:ok, %{changes: [], left: []}}})

      left = [%{name: "Counter", reason: "destructive"}]
      assert {:deny, reason} = flush(may, [], %{operation: {:ok, %{changes: [], left: left}}})
      assert reason =~ "Counter: destructive"
    end

    test "an input that it doesn't have is refused" do
      assert {:deny, reason} = flush(%{"save" => :allow}, [], %{"tool_input" => %{"all" => true}})
      assert reason =~ "all"
      assert {:deny, _} = flush(%{"save" => :allow}, [], %{"tool_input" => "x"})
    end

    test "so has a push" do
      waiting = {:ok, %{kind: :push, changes: [%{what: "ab Fix"}]}}

      push = fn may, cases, operation ->
        request = %{
          "tool_name" => "mcp__beamtalk__push",
          "tool_input" => %{"title" => "t"},
          :operation => operation,
          :cases => cases
        }

        Permission.decide(request, :auto, MapSet.new(["push", :code]), [], [], may)
      end

      assert push.(%{"commit" => :allow, "save" => :allow}, [], waiting) == {:ask, "push"}
      assert push.(%{"push" => :allow}, [], waiting) == :allow
      assert push.(%{"push" => :allow}, ["others_changes"], waiting) == {:ask, "push"}
      assert push.(%{"push" => :unknown}, [], waiting) == {:ask, "push"}
      assert push.(%{"push" => :allow}, [], {:error, "No."}) == {:deny, "No."}
      assert {:deny, _} = push.(%{"push" => :allow}, [], nil)
      assert {:deny, _} = push.(%{"push" => :off}, [], waiting)

      assert {:deny, why} =
               push.(%{"push" => :allow, "others_changes" => :off}, ["others_changes"], waiting)

      assert why =~ "didn't make in this conversation"
      assert Permission.once?("push")
    end

    test "a commit has its own key and cases" do
      waiting = {:ok, %{kind: :commit, changes: [%{what: "a.md"}]}}

      commit = fn may, cases, operation ->
        request = %{
          "tool_name" => "mcp__beamtalk__commit",
          "tool_input" => %{"message" => "m", "files" => ["a.md"]},
          :operation => operation,
          :cases => cases
        }

        Permission.decide(request, :auto, MapSet.new(["commit", "save", :code]), [], [], may)
      end

      all = %{"commit" => :allow, "main_branch" => :allow, "others_changes" => :allow}
      assert commit.(%{"save" => :allow}, [], waiting) == {:ask, "commit"}
      assert commit.(all, ["main_branch", "others_changes"], waiting) == :allow
      assert {:deny, _} = commit.(%{all | "commit" => :off}, [], waiting)
      assert commit.(all, [], {:error, "No."}) == {:deny, "No."}
      assert Permission.once?("commit")

      for {key, says} <- [{"main_branch", "new_branch"}, {"others_changes", "commit"}] do
        assert commit.(%{all | key => :ask}, [key], waiting) == {:ask, "commit"}
        assert {:deny, why} = commit.(%{all | key => :off}, [key], waiting)
        assert why =~ says

        assert Permission.turned_off(%{tool: "commit", cases: [key]}, %{key => :off}) ==
                 {:deny, why}
      end
    end

    test "what was turned off since the question is refused" do
      question = %{tool: "flush", file: nil, cases: ["removals"]}
      assert Permission.turned_off(question, %{"others_changes" => :off}) == nil
      assert {:deny, _} = Permission.turned_off(question, %{"removals" => :off})
      assert {:deny, _} = Permission.turned_off(question, %{"save" => :off})
    end
  end

  test "for class comments the settings decide, too" do
    request = %{
      "tool_name" => "mcp__beamtalk__change_class_comment",
      "tool_input" => %{"class" => "Counter", "comment" => "Counts."}
    }

    decide = fn mode, may, allowed ->
      Permission.decide(request, mode, MapSet.new(allowed), @reading, [], may)
    end

    ask = {:ask, "change_class_comment"}

    for {value, in_ask, in_auto} <- [
          {nil, ask, :allow},
          {:allow, :allow, :allow},
          {:unknown, ask, ask}
        ] do
      may = if value, do: %{"files" => value}, else: %{}
      assert decide.(:ask, may, []) == in_ask
      assert decide.(:auto, may, []) == in_auto
      assert decide.(:ask, may, ["change_class_comment"]) == :allow
    end

    for mode <- [:ask, :auto, :wary] do
      assert {:deny, reason} = decide.(mode, %{"files" => :off}, ["change_class_comment"])
      assert Permission.refused?(reason)
    end

    # The key is about files and comments, and not about code.
    code = %{request | "tool_name" => "mcp__beamtalk__save_method", "tool_input" => %{}}

    for value <- [:off, :allow] do
      may = %{"files" => value}
      assert Permission.decide(code, :ask, MapSet.new(), [], [], may) == {:ask, "save_method"}
    end
  end

  test "its own tools ask only for what is outside the project, and others do not exist" do
    for mode <- [:ask, :auto],
        tool <- ["Read", "Grep", "Glob", "Bash", "mcp__mail__send", "mcp__beamtalk", nil] do
      assert {:deny, reason} = decide(tool, mode, [:code])
      # The step then says "not allowed", as after the person's no.
      assert Permission.refused?(reason)
    end
  end

  test "a tool of a named server is asked in both modes, and only that tool is then allowed" do
    get = "mcp__linear__get_issue"

    ask = fn tool, mode, allowed ->
      request = %{"tool_name" => tool, "tool_input" => %{"id" => "1"}}
      Permission.decide(request, mode, MapSet.new(allowed), @reading, ["linear"])
    end

    for mode <- [:ask, :auto] do
      assert ask.(get, mode, []) == {:ask, get}
      assert ask.(get, mode, [:code, "get_issue"]) == {:ask, get}
      assert ask.(get, mode, [get]) == :allow
      assert ask.("mcp__linear__close", mode, [get]) == {:ask, "mcp__linear__close"}
      assert {:deny, _} = ask.("mcp__linea__get_issue", mode, [])
      assert {:deny, _} = ask.("mcp__github__get_issue", mode, [])
    end

    # What the server marks as reading runs in Auto, and only a real `true` is a mark.
    marked = fn mark, mode, servers ->
      request = %{"tool_name" => get, "tool_input" => %{}, "read_only" => mark}
      Permission.decide(request, mode, MapSet.new(), @reading, servers)
    end

    for mode <- [:auto, :wary], do: assert(marked.(true, mode, ["linear"]) == :allow)
    assert marked.(true, :ask, ["linear"]) == {:ask, get}
    assert {:deny, _} = marked.(true, :auto, ["github"])

    for mark <- [false, nil, "true", 1],
        do: assert(marked.(mark, :auto, ["linear"]) == {:ask, get})

    # For a tool of the workspace the mark means nothing.
    request = %{"tool_name" => "mcp__beamtalk__save_method", "read_only" => true}
    assert Permission.decide(request, :wary, MapSet.new(), @reading) == {:ask, "save_method"}

    # A name that a tool of the workspace has, too, is still the server's.
    assert ask.("mcp__linear__read_method", :auto, []) == {:ask, "mcp__linear__read_method"}
  end

  test "its to-do list is its own, in both modes" do
    for mode <- [:ask, :auto],
        tool <- ~w(TaskCreate TaskGet TaskList TaskUpdate),
        do: assert(decide(tool, mode) == :allow)

    for tool <- ~w(Task TaskStop TaskOutput), do: assert({:deny, _} = decide(tool, :auto))
  end

  test "looking up tools asks nothing, and is there only with a server of the person" do
    request = %{"tool_name" => "ToolSearch", "tool_input" => %{"query" => "issues"}}

    for mode <- [:ask, :auto, :wary] do
      assert Permission.decide(request, mode, MapSet.new(), @reading, ["linear"]) == :allow
      assert {:deny, _} = Permission.decide(request, mode, MapSet.new(), @reading, [])
    end
  end

  test "allowing a kind allows that kind" do
    assert decide("mcp__beamtalk__save_method", :ask, ["save_method"]) == :allow
    assert decide("mcp__beamtalk__rename_class", :ask, ["save_method"]) == {:ask, "rename_class"}
    assert decide("mcp__beamtalk__save_method", :ask, [:code]) == {:ask, "save_method"}
  end

  test "what runs code, and what nobody here knows, is code" do
    for tool <- ~w(evaluate profile something_new),
        do: assert(decide("mcp__beamtalk__" <> tool, :ask) == {:ask, :code})

    remove = "mcp__beamtalk__remove_method"
    assert decide(remove, :ask) == {:ask, "remove_method"}
    assert decide(remove, :ask, ["remove_method"], %{"if_absent" => "[1]"}) == {:ask, :code}
  end
end
