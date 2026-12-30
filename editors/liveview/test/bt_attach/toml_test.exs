# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.TomlTest do
  use ExUnit.Case, async: true

  alias BtAttach.Toml

  describe "parse/1 — the ide.toml subset" do
    test "parses the ADR 0091 example file" do
      source = """
      # ~/.beamtalk/ide.toml
      [oidc]
      issuer            = "https://idp.example.com"
      client_id         = "beamtalk-ide"
      redirect_uri      = "https://ide.example.com/oidc/callback"
      groups_claim      = "groups"
      client_secret_env = "BT_OIDC_CLIENT_SECRET"

      [oidc.roles]
      owner    = ["beamtalk-owners", "platform-admins"]
      observer = ["beamtalk-observers"]
      """

      assert {:ok, map} = Toml.parse(source)

      assert map["oidc"]["issuer"] == "https://idp.example.com"
      assert map["oidc"]["client_id"] == "beamtalk-ide"
      assert map["oidc"]["redirect_uri"] == "https://ide.example.com/oidc/callback"
      assert map["oidc"]["groups_claim"] == "groups"
      assert map["oidc"]["client_secret_env"] == "BT_OIDC_CLIENT_SECRET"

      assert map["oidc"]["roles"]["owner"] == ["beamtalk-owners", "platform-admins"]
      assert map["oidc"]["roles"]["observer"] == ["beamtalk-observers"]
    end

    test "blank input is an empty map" do
      assert {:ok, %{}} = Toml.parse("")
      assert {:ok, %{}} = Toml.parse("\n\n   \n")
    end

    test "whole-line and trailing comments are ignored" do
      assert {:ok, map} =
               Toml.parse("""
               # a comment
               [oidc]
               issuer = "https://idp"   # trailing comment
               """)

      assert map["oidc"]["issuer"] == "https://idp"
    end

    test "a # inside a quoted string is not treated as a comment" do
      assert {:ok, map} = Toml.parse(~s([oidc]\nclient_id = "ab#cd"\n))
      assert map["oidc"]["client_id"] == "ab#cd"
    end

    test "honours \\\" and \\\\ escapes in strings" do
      assert {:ok, map} = Toml.parse(~S([oidc]
      issuer = "a\"b\\c"
      ))

      assert map["oidc"]["issuer"] == "a\"b\\c"
    end

    test "empty array yields an empty list" do
      assert {:ok, map} = Toml.parse("[oidc.roles]\nowner = []\n")
      assert map["oidc"]["roles"]["owner"] == []
    end

    test "array element commas inside strings are not split points" do
      assert {:ok, map} = Toml.parse(~s([oidc.roles]\nowner = ["a,b", "c"]\n))
      assert map["oidc"]["roles"]["owner"] == ["a,b", "c"]
    end

    test "nested tables merge rather than clobber the parent" do
      assert {:ok, map} =
               Toml.parse("""
               [oidc]
               issuer = "x"
               [oidc.roles]
               owner = ["g"]
               """)

      assert map["oidc"]["issuer"] == "x"
      assert map["oidc"]["roles"]["owner"] == ["g"]
    end

    test "rejects unsupported bare (non-string) values with a line number" do
      assert {:error, {:unsupported, 2, _}} = Toml.parse("[oidc]\nttl = 3600\n")
      assert {:error, {:unsupported, 2, _}} = Toml.parse("[oidc]\nenabled = true\n")
    end

    test "rejects a malformed table header" do
      assert {:error, {:malformed, 1, _}} = Toml.parse("[oidc\n")
      assert {:error, {:malformed, 1, _}} = Toml.parse("[]\n")
    end

    test "rejects an unterminated string" do
      assert {:error, {:malformed, 2, _}} = Toml.parse(~s([oidc]\nissuer = "oops\n))
    end

    test "rejects a key with no =" do
      assert {:error, {:malformed, 2, _}} = Toml.parse("[oidc]\nissuer\n")
    end
  end

  describe "parser divergence from the Rust `toml` crate (BT-3005)" do
    # The desktop broker's `oidc_guard.rs` parses the same `ide.toml` file
    # with the full `toml` crate to decide whether to refuse spawning a
    # front. These are standard TOML for a populated `[oidc]` table. This
    # reader doesn't expand them, so it has to refuse the file: a front that
    # reads past them would run without the sign-in that the person wrote.
    test "a dotted key and a key in quotes are refused, not read past" do
      assert {:error, {:malformed, 1, _}} = Toml.parse(~s(oidc.issuer = "https://idp"\n))
      assert {:error, {:malformed, 1, _}} = Toml.parse(~s(["oidc"]\nissuer = "https://idp"\n))
      assert {:error, {:malformed, 2, _}} = Toml.parse(~s([oidc]\n"issuer" = "https://idp"\n))
    end

    test "a key or a table that is there twice is refused" do
      for {source, line} <- [
            {~s([a]\nb = "off"\nb = "allow"\n), 3},
            {~s([a]\nb = "off"\n[a]\nc = "x"\n), 3},
            {~s([a.b]\nc = "off"\n[a]\nb = "x"\n), 4}
          ],
          do: assert({:error, {:malformed, ^line, _}} = Toml.parse(source))

      # In any order, a table and the one above it are two.
      assert Toml.parse("[a.b]\n[a]\nc = \"x\"\n") == {:ok, %{"a" => %{"b" => %{}, "c" => "x"}}}
    end

    test "escapes are those of TOML, and control characters are none" do
      assert Toml.parse(~S(a = "\r\b\f\u0065\U0001F600")) == {:ok, %{"a" => "\r\b\fe😀"}}

      for text <- [~S(\x), ~S(\u12), ~S(\uD800), ~S(\U00110000), ~S(\u+123), "\r", "\e", <<0>>],
          do: assert({:error, {:malformed, 1, _}} = Toml.parse(~s(a = "#{text}")))
    end
  end

  describe "further parse/1 error branches (BT-3311)" do
    test "rejects a pair with an empty key" do
      assert {:error, {:malformed, 2, _}} = Toml.parse("[oidc]\n= \"x\"\n")
    end

    test "rejects an array containing a non-string (bare) element" do
      assert {:error, {:malformed, 2, _}} =
               Toml.parse(~s([oidc.roles]\nowner = [invalid, "b"]\n))
    end

    test "an array element's escaped quote does not break comma-splitting" do
      # Exercises `split_array_elements/5`'s backslash/quote-toggle clauses —
      # distinct from `unquote_chars/2`'s own `\"` handling (already covered
      # by the scalar-string escape test above), since arrays track quote
      # state independently while splitting on top-level commas.
      source = ~S([oidc.roles]
      owner = ["a\"b", "c"]
      )

      assert {:ok, map} = Toml.parse(source)
      assert map["oidc"]["roles"]["owner"] == ["a\"b", "c"]
    end

    test "honours \\n and \\t escapes in strings" do
      source = ~S([oidc]
      issuer = "line1\nline2\ttab"
      )

      assert {:ok, map} = Toml.parse(source)
      assert map["oidc"]["issuer"] == "line1\nline2\ttab"
    end

    test "rejects extra characters after a closing quote" do
      assert {:error, {:malformed, 2, _}} = Toml.parse("[oidc]\nissuer = \"abc\"junk\n")
    end
  end

  describe "what once raised" do
    test "bytes that are no text, and a table where a value is" do
      assert {:error, {:malformed, 2, _}} = Toml.parse(<<"[a]\n# ", 0xFF, "\n">>)
      assert {:error, {:malformed, 3, _}} = Toml.parse("[a]\nb = [\"x\"]\n[a.b]\nc = \"1\"\n")
      assert {:error, {:malformed, 3, _}} = Toml.parse("[a]\nb = \"x\"\n[a.b.c]\n")
    end
  end

  describe "put/4" do
    defp put(source, value \\ ["linear"]), do: Toml.put(source, ["agent"], "mcp", value)

    test "changes the value, and no other byte" do
      before =
        "# Mine\n\n[oidc.roles]\nowner = [\"a\"]  # who\n\n[agent]\n# On\nprovider = \"claude\"\n"

      behind = "\n[later]\nmcp = [\"x\"]\n# End"

      assert put(before <> "  mcp=  [\"github\"]\t# mine, [not] \"yours\"\n" <> behind) ==
               {:ok, before <> "  mcp=  [\"linear\"]\t# mine, [not] \"yours\"\n" <> behind}

      assert put(before <> "mcp = [\"github\"]" <> behind, []) ==
               {:ok, before <> "mcp = []" <> behind}
    end

    test "adds the line behind the last value of the table, else behind its name" do
      assert put("[agent]\nprovider = \"claude\"\n# Why\n\n[b]\nx = \"1\"\n") ==
               {:ok,
                "[agent]\nprovider = \"claude\"\nmcp = [\"linear\"]\n# Why\n\n[b]\nx = \"1\"\n"}

      assert put("[ agent ] # on\n# mcp = [\"a\"]\n") ==
               {:ok, "[ agent ] # on\nmcp = [\"linear\"]\n# mcp = [\"a\"]\n"}

      assert put("[agent]\nprovider = \"claude\"") ==
               {:ok, "[agent]\nprovider = \"claude\"\nmcp = [\"linear\"]\n"}
    end

    test "adds the table at the end" do
      assert put("") == {:ok, "[agent]\nmcp = [\"linear\"]\n"}
      assert put("[b]\nx = \"1\"") == {:ok, "[b]\nx = \"1\"\n\n[agent]\nmcp = [\"linear\"]\n"}
    end

    test "a table below another one, with a text" do
      may = &Toml.put(&1, ["agent", "may"], "push", "off")
      assert may.("") == {:ok, "[agent.may]\npush = \"off\"\n"}

      assert may.("[agent]\nmcp = []\n[agent.may] # x\npush = \"ask\" # y\n[b]\npush = \"z\"\n") ==
               {:ok,
                "[agent]\nmcp = []\n[agent.may] # x\npush = \"off\" # y\n[b]\npush = \"z\"\n"}

      # What is in the table above it doesn't land in the one below.
      assert put("[agent]\n[agent.may]\npush = \"ask\"\n") ==
               {:ok, "[agent]\nmcp = [\"linear\"]\n[agent.may]\npush = \"ask\"\n"}

      assert may.("[agent]\nmay = \"x\"\n") == :error
      assert Toml.put("[agent.may]\npush = \"ask\"\n", ["agent"], "may", "x") == :error
    end

    test "keeps the line ends of Windows" do
      assert put("[agent]\r\nmcp = []\r\n# x\r\n") ==
               {:ok, "[agent]\r\nmcp = [\"linear\"]\r\n# x\r\n"}

      assert put("[agent]\r\nprovider = \"claude\"\r\n") ==
               {:ok, "[agent]\r\nprovider = \"claude\"\r\nmcp = [\"linear\"]\r\n"}
    end

    test "a value can't get out of its quotes" do
      odd = ["a\"]\nprovider = \"x", "b\\", "c\t#"]
      assert {:ok, new} = put("[agent]\nprovider = \"claude\"\n", odd)
      assert Toml.parse(new) == {:ok, %{"agent" => %{"provider" => "claude", "mcp" => odd}}}
    end

    test "what can't be seen is written as its number" do
      odd = ["a\rb", "\e[2J", <<0>>, "a\u202Eb", "\u2028", "é 😀"]
      assert {:ok, new} = put("", odd)
      assert Toml.parse(new) == {:ok, %{"agent" => %{"mcp" => odd}}}
      assert new =~ ~S("a\U0000000Db") and new =~ "é 😀"
      refute String.trim_trailing(new) =~ ~r/[\r\e\0\x{202E}\x{2028}]/u
      assert put("", [<<0xFF>>]) == :error
    end

    test "leaves a file alone that it doesn't understand, or that says it twice" do
      for source <- [
            "[agent]\nmcp = [\n  \"linear\",\n]\n",
            "[agent]\nn = 1\n",
            "[agent]\nmcp = [\"a\"]\nmcp = [\"b\"]\n",
            "[agent]\nmcp = [\"a\"]\n[agent]\nprovider = \"claude\"\n",
            "[agent.mcp]\nx = \"1\"\n[agent]\n[agent]\n",
            "agent = \"x\"\n",
            "[agent]\n\"mcp\" = [\"a\"]\n",
            "[\"agent\"]\nmcp = [\"a\"]\n",
            "agent.mcp = [\"a\"]\n",
            <<"[agent]\n# ", 0xFF, "\n">>
          ],
          do: assert(put(source) == :error)
    end
  end
end
