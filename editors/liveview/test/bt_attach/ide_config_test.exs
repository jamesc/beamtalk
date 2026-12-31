# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.IdeConfigTest do
  # Mutates process-global env vars, so not async.
  use ExUnit.Case, async: false

  alias BtAttach.IdeConfig

  @oidc_env ~w(BT_OIDC_ISSUER BT_OIDC_CLIENT_ID BT_OIDC_REDIRECT_URI BT_OIDC_GROUPS_CLAIM
               BT_OIDC_CLIENT_SECRET BT_OIDC_CLIENT_SECRET_ENV BT_IDE_CONFIG ACME_SECRET
               BT_OIDC_ROLES_OWNER BT_OIDC_ROLES_OBSERVER)

  setup do
    saved = Map.new(@oidc_env, fn k -> {k, System.get_env(k)} end)
    Enum.each(@oidc_env, &System.delete_env/1)

    on_exit(fn ->
      Enum.each(saved, fn
        {k, nil} -> System.delete_env(k)
        {k, v} -> System.put_env(k, v)
      end)
    end)

    {:ok, tmp: tmp_path()}
  end

  defp tmp_path do
    Path.join(System.tmp_dir!(), "ide_#{System.unique_integer([:positive])}.toml")
  end

  defp write!(path, contents) do
    File.write!(path, contents)
    on_exit(fn -> File.rm_rf(path) end)
    path
  end

  @full """
  [oidc]
  issuer            = "https://idp.example.com"
  client_id         = "beamtalk-ide"
  redirect_uri      = "https://ide.example.com/oidc/callback"
  client_secret_env = "ACME_SECRET"

  [oidc.roles]
  owner    = ["beamtalk-owners"]
  observer = ["beamtalk-observers"]
  """

  describe "disabled (opt-in)" do
    test "missing file and no env → OIDC not requested → {:ok, nil}", %{tmp: tmp} do
      assert {:ok, nil} = IdeConfig.load(tmp)
    end
  end

  describe "happy path" do
    test "resolves from file + secret env", %{tmp: tmp} do
      path = write!(tmp, @full)
      System.put_env("ACME_SECRET", "s3cret")

      assert {:ok, config} = IdeConfig.load(path)
      assert config.issuer == "https://idp.example.com"
      assert config.client_id == "beamtalk-ide"
      assert config.redirect_uri == "https://ide.example.com/oidc/callback"
      assert config.groups_claim == "groups"
      assert config.client_secret == "s3cret"
      assert config.roles["owner"] == ["beamtalk-owners"]
      assert config.roles["observer"] == ["beamtalk-observers"]
    end

    test "groups_claim defaults to \"groups\"", %{tmp: tmp} do
      path = write!(tmp, @full)
      System.put_env("ACME_SECRET", "s3cret")
      assert {:ok, %{groups_claim: "groups"}} = IdeConfig.load(path)
    end
  end

  describe "env overrides file (resolution order: env → file → error)" do
    test "BT_OIDC_ISSUER overrides the file value", %{tmp: tmp} do
      path = write!(tmp, @full)
      System.put_env("ACME_SECRET", "s3cret")
      System.put_env("BT_OIDC_ISSUER", "https://override.example.com")

      assert {:ok, config} = IdeConfig.load(path)
      assert config.issuer == "https://override.example.com"
    end

    test "pure 12-factor: no file, all keys from env", %{tmp: tmp} do
      System.put_env("BT_OIDC_ISSUER", "https://env-idp")
      System.put_env("BT_OIDC_CLIENT_ID", "env-client")
      System.put_env("BT_OIDC_REDIRECT_URI", "https://env/callback")
      System.put_env("BT_OIDC_CLIENT_SECRET", "env-secret")

      assert {:ok, config} = IdeConfig.load(tmp)
      assert config.issuer == "https://env-idp"
      assert config.client_secret == "env-secret"
      assert config.roles == %{}
    end
  end

  describe "fail-closed" do
    test "requested but missing client secret → error", %{tmp: tmp} do
      path = write!(tmp, @full)
      # ACME_SECRET intentionally unset.
      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "client secret"
    end

    test "missing a required key → error", %{tmp: tmp} do
      path =
        write!(tmp, """
        [oidc]
        client_id = "beamtalk-ide"
        redirect_uri = "https://ide/callback"
        client_secret_env = "ACME_SECRET"
        """)

      System.put_env("ACME_SECRET", "s3cret")
      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "issuer"
    end

    test "inline client_secret in TOML is rejected", %{tmp: tmp} do
      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret = "do-not-do-this"
        """)

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "must not appear inline"
    end

    test "load!/1 raises on an incomplete config", %{tmp: tmp} do
      path = write!(tmp, @full)

      assert_raise RuntimeError, ~r/Invalid IDE OIDC configuration/, fn ->
        IdeConfig.load!(path)
      end
    end
  end

  describe "client_secret_file (chmod 600)" do
    @describetag :unix

    test "reads a 0600 file", %{tmp: tmp} do
      secret_path = tmp <> ".secret"
      File.write!(secret_path, "file-secret\n")
      File.chmod!(secret_path, 0o600)
      on_exit(fn -> File.rm_rf(secret_path) end)

      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_file = "#{secret_path}"
        """)

      assert {:ok, config} = IdeConfig.load(path)
      assert config.client_secret == "file-secret"
    end

    test "refuses a group/other-readable secret file", %{tmp: tmp} do
      secret_path = tmp <> ".secret"
      File.write!(secret_path, "file-secret\n")
      File.chmod!(secret_path, 0o644)
      on_exit(fn -> File.rm_rf(secret_path) end)

      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_file = "#{secret_path}"
        """)

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "chmod 600"
    end

    test "an empty secret file (after trim) is rejected", %{tmp: tmp} do
      secret_path = tmp <> ".secret"
      File.write!(secret_path, "   \n")
      File.chmod!(secret_path, 0o600)
      on_exit(fn -> File.rm_rf(secret_path) end)

      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_file = "#{secret_path}"
        """)

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "client_secret_file is empty"
    end

    test "a client_secret_file that does not exist is reported not found", %{tmp: tmp} do
      missing_secret =
        Path.join(System.tmp_dir!(), "missing-secret-#{System.unique_integer([:positive])}")

      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_file = "#{missing_secret}"
        """)

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "client_secret_file not found"
    end

    test "a client_secret_file that is a directory yields an atom-reason read error", %{tmp: tmp} do
      # `File.stat/1` succeeds on a directory (so `check_secret_perms/2` passes
      # so long as it isn't group/other-writable), but `File.read/1` then
      # fails with an atom reason (`:eisdir`) distinct from `:enoent` —
      # `read_secret_file/1`'s `{:error, reason} when is_atom(reason)` branch.
      secret_dir = tmp <> ".secretdir"
      File.mkdir_p!(secret_dir)
      File.chmod!(secret_dir, 0o700)
      on_exit(fn -> File.rm_rf(secret_dir) end)

      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_file = "#{secret_dir}"
        """)

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "cannot read client_secret_file"
    end
  end

  describe "default_path/0 (BT-3311)" do
    test "falls back to ~/.beamtalk/ide.toml when BT_IDE_CONFIG is unset" do
      # setup/0 already deletes BT_IDE_CONFIG for every test in this module.
      path = IdeConfig.default_path()

      assert String.ends_with?(path, Path.join(".beamtalk", "ide.toml"))
    end

    test "load/0 (no path given) uses default_path/0 as the default argument" do
      path = tmp_path()
      System.put_env("BT_IDE_CONFIG", path)

      # The file doesn't exist, so this is deterministically "OIDC not
      # requested" regardless of what default_path/0 resolves to.
      assert {:ok, nil} = IdeConfig.load()
    end
  end

  describe "roles (BT-2421) further branches (BT-3311)" do
    test "a non-list role entry in the file is dropped rather than crashing", %{tmp: tmp} do
      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_env = "ACME_SECRET"

        [oidc.roles]
        owner = "not-a-list"
        observer = ["beamtalk-observers"]
        """)

      System.put_env("ACME_SECRET", "s3cret")

      assert {:ok, config} = IdeConfig.load(path)
      refute Map.has_key?(config.roles, "owner")
      assert config.roles["observer"] == ["beamtalk-observers"]
    end

    test "BT_OIDC_ROLES_OWNER overrides the file's owner group list", %{tmp: tmp} do
      path =
        write!(tmp, """
        [oidc]
        issuer = "https://idp"
        client_id = "id"
        redirect_uri = "https://ide/callback"
        client_secret_env = "ACME_SECRET"

        [oidc.roles]
        owner = ["file-owners"]
        """)

      System.put_env("ACME_SECRET", "s3cret")
      System.put_env("BT_OIDC_ROLES_OWNER", "env-owners, platform admins")

      assert {:ok, config} = IdeConfig.load(path)
      assert config.roles["owner"] == ["env-owners", "platform", "admins"]
    end
  end

  describe "agent/1 (BT-7277)" do
    test "the environment, then the file, then nothing", %{tmp: tmp} do
      on_exit(fn -> System.delete_env("BT_IDE_AGENT") end)
      path = write!(tmp, ~s([agent]\nprovider = "claude"\n))
      assert IdeConfig.agent(path) == "claude"
      # The file keeps asking for no OIDC.
      assert IdeConfig.load(path) == {:ok, nil}

      System.put_env("BT_IDE_AGENT", "off")
      assert IdeConfig.agent(path) == "off"
      System.delete_env("BT_IDE_AGENT")

      assert IdeConfig.agent(write!(tmp, "[agent]\n")) == nil
      assert IdeConfig.agent(write!(tmp, "[agent]\nprovider = 1\n")) == nil
      assert IdeConfig.agent(Path.join(tmp, "none.toml")) == nil
    end

    test "the longest turn", %{tmp: tmp} do
      on_exit(fn -> System.delete_env("BT_IDE_AGENT_TURN_MINUTES") end)
      path = write!(tmp, ~s([agent]\nturn_minutes = "60"\n))
      assert IdeConfig.agent_turn_minutes(path) == "60"

      # No number without quotes: the file is refused, and the front doesn't start.
      bare = write!(tmp, "[agent]\nturn_minutes = 60\n")
      assert {:error, _} = IdeConfig.load(bare)
      File.write!(path, ~s([agent]\nturn_minutes = "60"\n))
      System.put_env("BT_IDE_AGENT_TURN_MINUTES", "5")
      assert IdeConfig.agent_turn_minutes(path) == "5"

      assert BtAttach.Agent.turn_ms("5") == {:ok, 300_000}
      assert BtAttach.Agent.turn_ms(nil) == {:ok, 1_800_000}

      for bad <- ["0", "-1", "ten", "5m", "1.5", "99999"],
          do: assert({:error, "The agent's longest turn" <> _} = BtAttach.Agent.turn_ms(bad))
    end

    test "more files that stay closed", %{tmp: tmp} do
      path = write!(tmp, ~s([agent]\ndeny_read = ["secrets/**", "*.sqlite"]\n))
      assert IdeConfig.agent_deny_read(path) == ["secrets/**", "*.sqlite"]
      assert IdeConfig.agent_deny_read(write!(tmp, "[agent]\n")) == nil
    end

    test "the person's own MCP servers", %{tmp: tmp} do
      path = write!(tmp, ~s([agent]\nmcp = ["linear", "github"]\n))
      assert IdeConfig.agent_mcp(path) == ["linear", "github"]
      assert IdeConfig.agent_mcp(write!(tmp, "[agent]\n")) == nil
      # A list over several lines, which this reader doesn't know.
      assert {:error, "ide.toml parse error" <> _} =
               IdeConfig.agent_mcp(write!(tmp, ~s([agent]\nmcp = [\n  "linear",\n]\n)))
    end

    test "what counts for the agent, with the doubts", %{tmp: tmp} do
      special = ~w(beamtalk_toml running_files removals others_changes main_branch)
      ask = Map.new(~w(files save commit push) ++ special, &{&1, :ask})
      unknown = Map.new(ask, fn {key, _} -> {key, :unknown} end)
      may = ~s([agent.may]\nfiles = "allow"\nsave = "off"\ncommit = "ask"\npush = "yes"\n)

      assert IdeConfig.agent_rights(write!(tmp, may)) ==
               %{ask | "files" => :allow, "save" => :off, "push" => :unknown}

      for text <- ["", "[agent]\n", "[agent.may]\n", ~s([oidc]\nissuer = "x"\n)],
          do: assert(IdeConfig.agent_rights(write!(tmp, text)) == ask)

      assert IdeConfig.agent_rights(tmp <> ".missing") == ask

      each = Enum.map_join(Map.keys(ask), &"#{&1} = \"off\"\n")

      assert IdeConfig.agent_rights(write!(tmp, "[agent.may]\n" <> each)) ==
               Map.new(ask, fn {key, _} -> {key, :off} end)

      # What it says can't be known, and could be an "off".
      for text <- [
            "[agent.may]\nfiles = off\n",
            ~s([agent.may]\nfile = "off"\n),
            ~s([agent.may]\n"files" = "off"\n),
            ~s(["agent".may]\nfiles = "off"\n),
            ~s([agent]\nmay.files = "off"\n),
            ~s(agent.may.files = "off"\n),
            ~s([agent]\nmay = "off"\n),
            ~s(agent = "off"\n),
            # Saved as Latin-1.
            <<"[agent.may]\nfiles = \"off\" # caf", 0xE9, "\n">>
          ],
          do: assert(IdeConfig.agent_rights(write!(tmp, text)) == unknown, inspect(text))

      assert IdeConfig.agent_rights(write!(tmp, ~s([agent.may]\nfiles = "Off"\n))) ==
               %{ask | "files" => :unknown}

      # A name that isn't known takes an "off" from nobody, and lets nothing go.
      text = ~s([agent.may]\nfiles = "allow"\nsave = "off"\ncomit = "off"\n)
      assert IdeConfig.agent_rights(write!(tmp, text)) == %{unknown | "save" => :off}
    end

    defp add(name, path),
      do: IdeConfig.change(["agent"], &%{"mcp" => Enum.uniq((&1["mcp"] || []) ++ [name])}, path)

    test "a server is named and taken out, and the rest stays", %{tmp: tmp} do
      source = ~s([agent]\nprovider = "claude" # me\n\n# Roles\n[oidc.roles]\nowner = ["a"]\n)
      path = write!(tmp, source)
      File.chmod!(path, 0o640)

      assert add("linear", path) == :ok
      assert add("github", path) == :ok
      assert add("linear", path) == :ok
      list = ~s(mcp = ["linear", "github"]\n)
      assert File.read!(path) == String.replace(source, "# me\n", "# me\n" <> list)

      assert IdeConfig.change(["agent"], &%{"mcp" => &1["mcp"] -- ["linear"]}, path) == :ok
      assert IdeConfig.agent_mcp(path) == ["github"]
      assert Bitwise.band(File.stat!(path).mode, 0o777) == 0o640
      assert Path.wildcard(path <> ".*") == []
    end

    test "a new ide.toml is the person's only, and a link stays a link", %{tmp: tmp} do
      dir = tmp <> ".d"
      on_exit(fn -> File.rm_rf(dir) end)
      path = Path.join(dir, "ide.toml")
      assert add("linear", path) == :ok
      assert File.read!(path) == ~s([agent]\nmcp = ["linear"]\n)
      assert Bitwise.band(File.stat!(path).mode, 0o777) == 0o600

      link = Path.join(dir, "link.toml")
      File.ln_s!("ide.toml", link)
      assert add("github", link) == :ok
      assert File.read_link!(link) == "ide.toml"
      assert IdeConfig.agent_mcp(path) == ["linear", "github"]
    end

    test "a file that can't be changed cleanly stays as it is", %{tmp: tmp} do
      for {source, why} <- [
            {~s([agent]\nmcp = [\n  "linear",\n]\n), "parse error"},
            {~s([agent]\nmcp = ["a"]\nmcp = ["b"]\n), "parse error"}
          ] do
        path = write!(tmp, source)
        assert {:error, sentence} = add("github", path)
        assert sentence =~ why
        assert sentence =~ "by hand"
        assert File.read!(path) == source
      end

      File.rm!(tmp)
      File.mkdir!(tmp)
      assert {:error, _} = add("github", tmp)
    end

    test "a link behind a link leads where the system goes", %{tmp: tmp} do
      dir = tmp <> ".d"
      on_exit(fn -> File.rm_rf(dir) end)
      File.mkdir_p!(Path.join(dir, "dots/deep"))
      File.mkdir_p!(Path.join(dir, "home"))
      real = Path.join(dir, "dots/ide.toml")
      # Where the text of the link would lead: `home/` and not `dots/`.
      other = Path.join(dir, "home/ide.toml")
      File.write!(real, "[agent]\n")
      File.write!(other, "# Another file\n")
      File.ln_s!(Path.join(dir, "dots/deep"), Path.join(dir, "home/sub"))
      link = Path.join(dir, "link.toml")
      File.ln_s!("home/sub/../ide.toml", link)

      assert add("linear", link) == :ok
      assert File.read!(real) == ~s([agent]\nmcp = ["linear"]\n)
      assert File.read!(other) == "# Another file\n"

      loop = Path.join(dir, "loop.toml")
      File.ln_s!("loop.toml", loop)
      assert {:error, "ide.toml is a link that leads nowhere" <> _} = add("linear", loop)
    end

    test "a file with a second name stays as it is", %{tmp: tmp} do
      path = write!(tmp, "[agent]\n")
      second = path <> ".second"
      on_exit(fn -> File.rm(second) end)
      File.ln!(path, second)
      assert {:error, "ide.toml has another name" <> _} = add("linear", path)
      assert File.read!(path) == "[agent]\n"
    end

    test "all values of a change are written, or none", %{tmp: tmp} do
      path = write!(tmp, ~s([agent.tools.linear]\nask = ["get"]\nallow = []\n))
      tools = ["agent", "tools", "linear"]
      to_allow = fn %{"ask" => ["get"], "allow" => []} -> %{"ask" => [], "allow" => ["get"]} end
      assert IdeConfig.change(tools, to_allow, path) == :ok
      assert IdeConfig.agent_tools("linear", path) == %{others: :ask, tools: %{"get" => :allow}}

      source = File.read!(path)
      wrong = fn _ -> %{"allow" => ["x"], "headers" => ["y"]} end
      assert {:error, _} = IdeConfig.change(tools, wrong, path)
      assert File.read!(path) == source
    end

    test "only the agent's settings can be written", %{tmp: tmp} do
      path = write!(tmp, "[agent]\n")

      for {table, key, value} <- [
            {["oidc"], "issuer", "x"},
            {["oidc", "roles"], "owner", ["x"]},
            {["agent"], "mcp", "linear"},
            {["agent"], "x\n[oidc]\nissuer", "x"},
            {["agent", "may"], "force", "allow"},
            {["agent", "may"], "commit", "banana"},
            {["agent"], "start", "banana"},
            {["agent", "tools"], "others", "allow"},
            {["agent", "tools", "a]\n[oidc"], "others", "allow"},
            {["agent", "tools", "a.b"], "others", "allow"}
          ] do
        assert {:error, _} = IdeConfig.change(table, fn _ -> %{key => value} end, path)
        assert File.read!(path) == "[agent]\n"
      end
    end

    test "what the agent may do", %{tmp: tmp} do
      keys =
        ~w(files save commit push) ++
          ~w(beamtalk_toml running_files removals others_changes main_branch)

      ask = Map.new(keys, &{&1, :ask})
      assert IdeConfig.agent_may_unclear(tmp) == []
      assert IdeConfig.agent_may(tmp) == ask
      assert IdeConfig.agent_start(tmp) == :confirm
      assert IdeConfig.agent_mcp_trusted(tmp) == []

      path =
        write!(tmp, """
        [agent]
        start = "auto"
        mcp_trusted = ["linear"]
        [agent.may]
        files = "allow"
        save = "Allow"
        commit = ["allow"]
        push = "off"
        force = "allow"
        """)

      assert IdeConfig.agent_may(path) == %{ask | "files" => :allow, "push" => :off}

      # What isn't understood is named, and asks.
      assert IdeConfig.agent_may_unclear(path) ==
               ["commit = …", ~s(force = "allow"), ~s(save = "Allow")]

      assert IdeConfig.agent_start(path) == :auto
      assert IdeConfig.agent_mcp_trusted(path) == ["linear"]

      # A file with a mistake anywhere allows nothing.
      File.write!(path, "[agent.may]\nfiles = \"allow\"\n[agent]\nn = 1\n")
      assert IdeConfig.agent_may(path) == ask

      File.write!(path, "[agent]\nmay = \"allow\"\ntools = \"allow\"\nstart = \"x\"\n")
      assert IdeConfig.agent_may(path) == ask
      assert IdeConfig.agent_may_unclear(path) == [~s(may = "allow")]
      assert IdeConfig.agent_tools("linear", path) == %{others: :ask, tools: %{}}
      assert IdeConfig.agent_start(path) == :confirm
    end

    test "a value that was taken back is none, and a variable wins", %{tmp: tmp} do
      on_exit(fn -> System.delete_env("BT_IDE_AGENT_MODEL") end)
      path = write!(tmp, "[agent]\nmodel = \"\"\neffort = \"\"\nturn_minutes = \"\"\n")
      assert IdeConfig.agent_model(path) == nil
      assert IdeConfig.agent_effort(path) == nil
      assert IdeConfig.agent_turn_minutes(path) == nil
      assert IdeConfig.agent_variable("model") == nil
      System.put_env("BT_IDE_AGENT_MODEL", "opus")
      assert IdeConfig.agent_model(path) == "opus"
      assert IdeConfig.agent_variable("model") == "BT_IDE_AGENT_MODEL"

      # The other keys have no variable, whatever is in the environment.
      for key <- ~w(start mcp mcp_trusted deny_read) do
        name = "BT_IDE_AGENT_" <> String.upcase(key)
        System.put_env(name, "auto")
        on_exit(fn -> System.delete_env(name) end)
        assert IdeConfig.agent_variable(key) == nil
      end

      assert IdeConfig.agent_start(path) == :confirm

      assert IdeConfig.readable(path) == :ok
      assert IdeConfig.readable(tmp <> ".none") == :ok
      File.write!(path, "[agent]\nmodel = made-up-key\n")
      assert {:error, why} = IdeConfig.readable(path)
      assert why =~ "line 2"
      refute why =~ "made-up-key"
    end

    test "a tool in two lists has the stricter choice", %{tmp: tmp} do
      path =
        write!(tmp, """
        [agent.tools.linear]
        others = "allow"
        allow = ["a", "b", "c"]
        ask = ["b", "c"]
        off = ["c"]
        """)

      assert IdeConfig.agent_tools("linear", path) ==
               %{others: :allow, tools: %{"a" => :allow, "b" => :ask, "c" => :off}}

      assert IdeConfig.agent_tools("github", path) == %{others: :ask, tools: %{}}
    end

    test "a mistake among a server's tools allows nothing", %{tmp: tmp} do
      for wrong <- [
            ~s(off = "delete"),
            ~s(ask = "delete"),
            ~s(Off = ["delete"]),
            ~s("off" = ["delete"]),
            ~s(off = ["del\\x65te"]),
            ~s(off = ["delete"]\noff = ["other"]),
            ~s([agent.tools.linear.off]\ndelete = "x")
          ] do
        path =
          write!(tmp, ~s([agent.tools.linear]\nothers = "allow"\nallow = ["get"]\n#{wrong}\n))

        tools = IdeConfig.agent_tools("linear", path)
        assert tools.others == :ask
        refute :allow in Map.values(tools.tools)
      end
    end

    test "nothing in the file makes the start fall over", %{tmp: tmp} do
      for source <- [
            ~s(oidc = "x"\n),
            ~s(oidc = ["x"]\n),
            String.replace(@full, "ACME_SECRET", "A=B"),
            String.replace(@full, "ACME_SECRET", ~S(A\u0000B))
          ],
          do: assert({:error, <<_, _::binary>>} = IdeConfig.load(write!(tmp, source)))
    end

    test "pages that write at the same time lose nothing", %{tmp: tmp} do
      path = write!(tmp, "[agent]\n")
      names = for n <- 1..20, do: "s#{n}"

      assert names
             |> Task.async_stream(&add(&1, path))
             |> Enum.all?(&(&1 == {:ok, :ok}))

      assert Enum.sort(IdeConfig.agent_mcp(path)) == Enum.sort(names)
    end

    test "the model and the effort", %{tmp: tmp} do
      on_exit(fn -> for n <- ~w(MODEL EFFORT), do: System.delete_env("BT_IDE_AGENT_#{n}") end)
      path = write!(tmp, ~s([agent]\nmodel = "sonnet"\neffort = "low"\n))
      assert {IdeConfig.agent_model(path), IdeConfig.agent_effort(path)} == {"sonnet", "low"}

      System.put_env("BT_IDE_AGENT_MODEL", "claude-opus-9-1")
      System.put_env("BT_IDE_AGENT_EFFORT", "max")
      assert IdeConfig.agent_model(path) == "claude-opus-9-1"
      assert IdeConfig.agent_effort(path) == "max"
    end
  end

  describe "read_file/1 further error branches (BT-3311)" do
    test "an ide.toml parse error is reported with its line number", %{tmp: tmp} do
      path = write!(tmp, "[oidc\nissuer = \"https://idp\"\n")

      assert {:error, message} = IdeConfig.load(path)
      assert message =~ "ide.toml parse error"
      assert message =~ "line 1"
    end

    test "a non-enoent file read error is reported (path is a directory)", %{tmp: tmp} do
      # `File.read/1` on a directory fails with an atom reason distinct from
      # `:enoent` — `read_file/1`'s final `{:error, reason} -> {:error, "cannot
      # read ..."}` branch.
      File.mkdir_p!(tmp)
      on_exit(fn -> File.rm_rf(tmp) end)

      assert {:error, message} = IdeConfig.load(tmp)
      assert message =~ "cannot read #{tmp}"
    end
  end
end
