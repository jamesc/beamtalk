# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.ServersTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.Servers

  @moduletag :tmp_dir

  @key "made-up-key-0123456789"
  @url "https://mcp.example.com/mcp"

  defp read(names, dir, settings) do
    text = if is_binary(settings), do: settings, else: Jason.encode!(settings)
    File.write!(Path.join(dir, ".claude.json"), text)
    Servers.read(names, "/p", %{"HOME" => dir})
  end

  defp http(more \\ %{}), do: Map.merge(%{"type" => "http", "url" => @url}, more)

  test "only the named ones, the project's before the person's", %{tmp_dir: dir} do
    own = http(%{"headers" => %{"Authorization" => "Bearer " <> @key}, "alwaysLoad" => true})

    settings = %{
      "oauthAccount" => %{"x" => "y"},
      "mcpServers" => %{"linear" => http(), "github" => http(), "mail" => http()},
      "projects" => %{
        "/p" => %{"mcpServers" => %{"linear" => own}},
        "/p/other" => %{"mcpServers" => %{"github" => own}}
      }
    }

    servers = read(["linear", "github", "linear"], dir, settings)
    assert Servers.names(servers) == ["github", "linear"]
    assert servers.refused == []
    # Only the fields that the IDE knows.
    assert servers.definitions.() == %{
             "linear" => Map.delete(own, "alwaysLoad"),
             "github" => http()
           }

    assert servers.addresses["linear"] == "https://mcp.example.com"
    # Neither a log nor a crash report shows more.
    refute inspect(servers, limit: :infinity) =~ @key
    refute to_string(:io_lib.format("~p", [servers])) =~ @key
  end

  test "a project below the root of its repository", %{tmp_dir: dir} do
    project = Path.join(dir, "repo/apps/one")
    File.mkdir_p!(project)
    File.mkdir_p!(Path.join(dir, "repo/.git"))
    root = %{"linear" => http(%{"timeout" => 1}), "github" => http(%{"timeout" => 1})}

    settings = %{
      "mcpServers" => %{"linear" => http()},
      "projects" => %{
        Path.join(dir, "repo") => %{"mcpServers" => root},
        project => %{"mcpServers" => %{"github" => http(%{"timeout" => 2})}},
        dir => %{"mcpServers" => %{"mail" => http()}}
      }
    }

    File.write!(Path.join(dir, ".claude.json"), Jason.encode!(settings))
    servers = Servers.read(["linear", "github", "mail"], project, %{"HOME" => dir})

    assert %{"linear" => %{"timeout" => 1}, "github" => %{"timeout" => 2}} =
             servers.definitions.()

    assert [{"mail", _}] = servers.refused
  end

  test "another place of the settings, and none", %{tmp_dir: dir} do
    File.write!(
      Path.join(dir, ".claude.json"),
      Jason.encode!(%{"mcpServers" => %{"a" => http()}})
    )

    env = %{"HOME" => "/nowhere", "CLAUDE_CONFIG_DIR" => dir}
    assert Servers.names(Servers.read(["a"], "/p", env)) == ["a"]
    assert %{refused: [{"a", why}]} = Servers.read(["a"], "/p", %{"HOME" => "/nowhere"})
    assert why =~ "claude mcp add"
  end

  test "a definition that can't be used is left out, with a reason", %{tmp_dir: dir} do
    for {definition, reason} <- [
          {%{"command" => "npx", "args" => ["x"]}, "not a remote server"},
          {%{"type" => "stdio", "command" => "x", "url" => @url}, "not a remote server"},
          {%{"url" => @url}, "not a remote server"},
          {%{"type" => "ws", "url" => @url}, "not a remote server"},
          {http(%{"headersHelper" => "/bin/key"}), "a command makes its key"},
          {http(%{"headers" => %{"A" => "${KEY}"}}), "${…}"},
          {http(%{"url" => "https://${HOST}/x"}), "${…}"},
          {http(%{"url" => "file:///etc/passwd"}), "https address"},
          {http(%{"url" => "http://mcp.example.com/mcp"}), "https address"},
          {http(%{"url" => "https://LOCALHOST:8000/mcp"}), "on this machine"},
          {http(%{"url" => "https://a.localhost./mcp"}), "on this machine"},
          {http(%{"url" => "https://127.1.2.3/mcp"}), "on this machine"},
          {http(%{"url" => "https://127.1/mcp"}), "on this machine"},
          {http(%{"url" => "https://[::1]/mcp"}), "on this machine"},
          {http(%{"url" => "https://[::ffff:127.0.0.1]/mcp"}), "on this machine"},
          {"text", "not a remote server"}
        ] do
      servers = read(["linear"], dir, %{"mcpServers" => %{"linear" => definition}})
      assert Servers.names(servers) == []
      assert [{"linear", why}] = servers.refused
      assert why =~ reason
    end
  end

  test "a name that could stand for something else is refused", %{tmp_dir: dir} do
    for name <- ["beamtalk", "Beamtalk", "beamtalk__x", "_a", "a_", "a b", "", "a\n", "workspace"] do
      servers = read([name], dir, %{"mcpServers" => %{name => http()}})
      assert {[], [{^name, _}]} = {Servers.names(servers), servers.refused}
    end

    assert Servers.names(read(["a_b-1"], dir, %{"mcpServers" => %{"a_b-1" => http()}})) == [
             "a_b-1"
           ]
  end

  test "settings that can't be read are not shown", %{tmp_dir: dir} do
    for text <- [~s({"mcpServers": "#{@key}), "[1]"] do
      assert %{refused: [{"linear", why}]} = read(["linear"], dir, text)
      assert why =~ "can't read"
      refute why =~ @key
    end
  end

  test "a list that isn't one", %{tmp_dir: dir} do
    for names <- ["linear", [1], %{}] do
      assert %{refused: [{"mcp", why}]} = read(names, dir, %{})
      assert why =~ "list of names"
    end
  end

  test "a tool belongs to the server before the first two underscores" do
    assert Servers.tool("mcp__linear__get_issue") == {"linear", "get_issue"}
    assert Servers.tool("mcp__beamtalk__x__y") == {"beamtalk", "x__y"}

    for name <- ["mcp__linear", "mcp____x", "mcp__a__", "Read", :code, nil],
        do: assert(Servers.tool(name) == nil)
  end

  test "a question can't bring in a server's text", %{tmp_dir: dir} do
    servers = read(["linear"], dir, %{"mcpServers" => %{"linear" => http()}})

    for question <- [
          "/mcp__linear__triage",
          " \n/linear:triage 1",
          "/MCP__x",
          "see @linear:issue://7",
          ~s(@"linear:issue://7"),
          "(@Linear:x)"
        ],
        do: assert(Servers.brings_in?(servers, question), question)

    for question <- [
          "Why is /next slow?",
          "/next is slow: why?",
          "ask linear: 7",
          "a@b.example",
          "@field: x"
        ],
        do: refute(Servers.brings_in?(servers, question), question)

    refute Servers.brings_in?(Servers.none(), "/mcp__linear__triage")
  end

  test "a key with `=` in it is hidden, however it comes back", %{tmp_dir: dir} do
    for key <- ["QWxhZGRpbjpvcGVuc2VzYW1lMQ==", "abcdefgh=ijklmnop", "ab+cdefghijk/lm="] do
      for url <- [
            "#{@url}?key=#{key}",
            "#{@url}?a=1&#{key}",
            "#{@url}?key=#{URI.encode_www_form(key)}"
          ] do
        servers = read(["linear"], dir, %{"mcpServers" => %{"linear" => http(%{"url" => url})}})
        bare = String.trim_trailing(key, "=")

        for text <- [url, key, bare, URI.encode_www_form(bare)],
            do: refute(Servers.hide(servers, "no answer from #{text}.") =~ text, url)

        refute Servers.hide(servers, "at #{url}") =~ bare
      end
    end
  end

  test "headers that hold no key leave the texts alone", %{tmp_dir: dir} do
    headers = %{
      "X-MCP-Toolsets" => "pull_requests",
      "accept" => "application/json",
      "X-Api-Key" => @key
    }

    servers =
      read(["github"], dir, %{"mcpServers" => %{"github" => http(%{"headers" => headers})}})

    said = "pull_requests as application/json with "
    assert Servers.hide(servers, said <> @key) == said <> "[hidden]"

    for url <- [
          "https://api.githubcopilot.com/mcp/x/pull_requests",
          "https://api.githubcopilot.com/mcp/?toolsets=pull_requests"
        ] do
      servers = read(["github"], dir, %{"mcpServers" => %{"github" => http(%{"url" => url})}})
      assert Servers.hide(servers, "pull_requests") == "pull_requests"
    end

    # Of another service nothing is known.
    url = "https://mcp.example.com/mcp?tools=#{@key}"
    servers = read(["other"], dir, %{"mcpServers" => %{"other" => http(%{"url" => url})}})
    assert Servers.hide(servers, @key) == "[hidden]"
  end

  test "the keys go out of a text, and nothing else", %{tmp_dir: dir} do
    in_address = "another/made up key 42"

    url =
      "https://me:#{@key}-pw@mcp.example.com/mcp?token=#{URI.encode_www_form("x")}&k=" <>
        URI.encode(in_address, &URI.char_unreserved?/1)

    headers = %{"Authorization" => "Bearer " <> @key}
    settings = %{"mcpServers" => %{"linear" => http(%{"url" => url, "headers" => headers})}}
    servers = read(["linear"], dir, settings)
    assert servers.addresses["linear"] == "https://mcp.example.com"

    said = %{"content" => [%{"text" => "401 for #{@key} at #{url}, #{in_address}"}], "n" => 1}
    hidden = Servers.hide(servers, said)
    refute inspect(hidden) =~ @key
    refute inspect(hidden) =~ "another"

    assert %{"content" => [%{"text" => "401 for [hidden] at https://me:" <> _}], "n" => 1} =
             hidden

    assert Servers.hide(servers, "Bearer mcp true") == "Bearer mcp true"
    assert Servers.hide(Servers.none(), @key) == @key
  end

  test "the settings page gets all of them, and why one can't be used", %{tmp_dir: dir} do
    header = %{"headers" => %{"Authorization" => "Bearer " <> @key}}

    settings = %{
      "mcpServers" => %{
        "linear" => http(header),
        "files" => %{"type" => "stdio", "command" => "x"},
        "here" => http(%{"url" => "https://localhost/mcp"}),
        "a\"]\nprovider = \"x" => http(),
        "beamtalk" => http()
      },
      "projects" => %{
        "/p" => %{
          "mcpServers" => %{"github" => http(%{"url" => "https://g.example.com/#{@key}"})}
        },
        "/q" => %{"mcpServers" => %{"mail" => http()}}
      }
    }

    File.write!(Path.join(dir, ".claude.json"), Jason.encode!(settings))
    offers = Servers.offered(["linear", "gone", "files"], "/p", %{"HOME" => dir})

    shown = for one <- offers, do: {one.name, one.address, one.named?, one.why}

    assert shown == [
             {"a\"]\nprovider = \"x", nil, false,
              ~S("a\"]\nprovider = \"x" left out: not a name to use here.)},
             {"beamtalk", nil, false, ~s("beamtalk" left out: not a name to use here.)},
             {"files", nil, true, "files left out: not a remote server."},
             {"github", "https://g.example.com", false, nil},
             {"gone", nil, true, "gone left out: add it with `claude mcp add`."},
             {"here", nil, false, "here left out: it is on this machine."},
             {"linear", "https://mcp.example.com", true, nil}
           ]

    refute inspect(offers) =~ @key

    File.write!(Path.join(dir, ".claude.json"), "{")
    assert Servers.offered([], "/p", %{"HOME" => dir}) == []
    assert [%{why: "linear left out" <> _}] = Servers.offered(["linear"], "/p", %{"HOME" => dir})
  end
end
