# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Settings do
  @moduledoc """
  The settings page of `/next` (BT-7483). It shows what `ide.toml` says and changes it there
  (`BtAttach.IdeConfig.change/3`). The file stays the truth: it can be written by hand as well, and
  what the page doesn't know in it stays.

  Only the Owner of a front for one person changes anything, by a click on the page. The agent has
  no tool for it. With a sign-in (OIDC), or beyond this machine, the page only shows. No key is
  shown or asked for: those of the servers are in Claude Code's own files.

  How the page looks is kept in the browser (`look.js`), as it belongs to the person and not to a
  project.
  """

  use BtAttachWeb, :html

  import BtAttachWeb.Live.Next.Components, only: [trouble: 1]

  alias BtAttach.Agent, as: Setting
  alias BtAttach.Agent.{Choice, Claude, ClosedFiles, Conversation, Servers}
  alias BtAttach.{IdeConfig, Reach}
  alias BtAttachWeb.Live.Next.Agent

  @guide "https://www.beamtalk.dev/docs/beamtalk-ide-agent.html"

  # Each case in which the agent asks, besides those of code and of the person's servers: its key
  # in `[agent.may]`, its name, and what can happen with *Allow* (ADR 0169 Amendment 6). Only the
  # rows of `@shown` are on the page.
  @cases [
    {"files", "Change files and class comments",
     "They wait in Changes until they are saved. In Auto they change without a question, as code does."},
    {"save", "Save", "All that waits in Changes is written to the files."},
    {"commit", "Make a branch, commit", "Nobody looks at the commit before it is made."},
    {"push", "Push, prepare a pull request", "What is committed leaves this machine."},
    {"beamtalk_toml", "Change beamtalk.toml",
     "A new dependency brings code that runs with the next build."},
    {"running_files", "Change a file that can run something, or AGENTS.md",
     "A script, a hook or a workflow runs what the agent wrote."},
    {"removals", "Save that a class or method is gone or renamed",
     "The code is gone from the files. Git has what was committed."},
    {"others_changes", "Save, commit or push what isn't the agent's",
     "Your unfinished work can be saved, committed or published."},
    {"main_branch", "Commit to the main branch", "The commit isn't on a branch for review."}
  ]

  @choices [{"ask", "Ask"}, {"allow", "Allow"}, {"off", "Off"}]

  # The keys of what the agent can do today. Whoever builds one of the cases adds its key here:
  # a switch without effect only confuses.
  @shown ~w(files save commit beamtalk_toml running_files removals others_changes main_branch)

  # The tests show all of them.
  defp shown do
    keys = Application.get_env(:bt_attach, :settings_shown, @shown)
    Enum.filter(@cases, &(elem(&1, 0) in keys))
  end

  def init_assigns, do: %{settings: nil}

  @doc "Read what the page shows."
  def show(socket), do: assign(socket, :settings, read(socket.assigns))

  @doc "The page is left."
  def leave(socket), do: assign(socket, :settings, nil)

  defp read(assigns, error \\ nil) do
    owner? = assigns.role == :owner
    problem = with {:error, why} <- IdeConfig.readable(), do: why, else: (_ -> nil)
    # The sentence has the path of the file.
    problem = if owner? or problem == nil, do: problem, else: "The settings can't be read"

    shown = %{
      owner?: owner?,
      why_not: why_not(owner?, Reach.beyond()),
      problem: problem,
      error: error,
      sign_in: sign_in()
    }

    if owner?, do: Map.merge(shown, own(problem)), else: shown
  end

  # Of a file that can't be read nothing is shown as if it were a setting.
  defp own(problem) do
    %{
      path: IdeConfig.default_path(),
      running?: match?({:on, _}, Setting.status()),
      provider: IdeConfig.agent(),
      claude: Claude.find(),
      model: IdeConfig.agent_model(),
      effort: IdeConfig.agent_effort(),
      minutes: IdeConfig.agent_turn_minutes(),
      wrong:
        if(problem == nil,
          do: with({:error, why} <- Setting.checked(), do: why, else: (_ -> nil))
        ),
      start: IdeConfig.agent_start(),
      may: IdeConfig.agent_may(),
      unclear: IdeConfig.agent_may_unclear(),
      servers: servers(),
      trusted: IdeConfig.agent_mcp_trusted(),
      closed:
        with(more when is_list(more) <- IdeConfig.agent_deny_read(), do: more, else: (_ -> []))
    }
  end

  # Those that the file names stay on the page when nothing is known of them, to be taken out.
  defp servers do
    case Servers.offered() do
      {:ok, servers} ->
        {nil, servers}

      {:error, why} ->
        unknown = %{address: nil, named?: true, why: nil}
        {why, for(name <- Enum.uniq(named()), do: Map.put(unknown, :name, name))}
    end
  end

  defp named, do: Enum.filter(listing(IdeConfig.agent_mcp()), &is_binary/1)

  defp why_not(false, _reason), do: "Only the owner of this IDE changes its settings."

  defp why_not(true, :oidc),
    do: "This IDE has a sign-in, so there is no agent, and its settings are changed in the file."

  defp why_not(true, :remote_bind),
    do: "This IDE can be reached from other machines, so its settings are changed in the file."

  defp why_not(true, nil), do: nil

  # No secret is among it.
  defp sign_in do
    with %{} = oidc <- Application.get_env(:bt_attach, :oidc),
         do: Map.take(oidc, [:issuer, :client_id, :redirect_uri, :groups_claim])
  end

  @doc "What the person did on the page. Refused for anyone who may only look."
  def event(socket, event, params) do
    changes? =
      socket.assigns.settings != nil and
        why_not(socket.assigns.role == :owner, Reach.beyond()) == nil

    case changes? and change(event, params) do
      {:error, why} -> assign(socket, :settings, read(socket.assigns, why))
      {table, change} -> written(socket, IdeConfig.change(table, change))
      # Refused: the page may be older than the file, so it shows the file as it is now.
      nil -> show(socket)
      _ -> socket
    end
  end

  defp written(socket, result) do
    if result == :ok and Process.whereis(Conversation), do: Conversation.look_at_settings()
    error = with {:error, why} <- result, do: why, else: (_ -> nil)
    assign(socket, :settings, read(socket.assigns, error))
  end

  # The table of `ide.toml` and what changes there, for what a browser sent. Each says what will
  # be, and not that it is turned over: a second click changes nothing.
  defp change("set", %{"key" => key, "to" => value}) when is_binary(value) do
    if value in values(key), do: put(key, value)
  end

  defp change("minutes", %{"minutes" => minutes}) when is_binary(minutes) do
    minutes = String.trim(minutes)

    with {:ok, _ms} <- Setting.turn_ms(if(minutes != "", do: minutes)),
         do: put("turn_minutes", minutes)
  end

  defp change("may", %{"key" => key, "to" => value}) do
    if List.keymember?(shown(), key, 0) and List.keymember?(@choices, value, 0),
      do: {["agent", "may"], fn _ -> %{key => value} end}
  end

  defp change("close", %{"pattern" => pattern}) when is_binary(pattern) do
    pattern = String.trim(pattern)

    # Of a list that isn't one nobody knows what it was to close.
    with {:ok, _rules} <- ClosedFiles.rules([pattern]),
         {:ok, _rules} <- ClosedFiles.rules(IdeConfig.agent_deny_read()),
         do: listed("deny_read", pattern, true)
  end

  # Only one that is there: a value that isn't a list stays, as with `close`.
  defp change("reopen", %{"pattern" => pattern}) when is_binary(pattern) do
    if pattern in listing(IdeConfig.agent_deny_read()), do: listed("deny_read", pattern, false)
  end

  defp change("use", %{"name" => name, "on" => "false"}) when is_binary(name) do
    if name in named(),
      do: {["agent"], &Map.put(untrusted(&1, name), "mcp", without(&1, "mcp", name))}
  end

  defp change("trust", %{"name" => name, "on" => "false"}) when is_binary(name) do
    if name in IdeConfig.agent_mcp_trusted(), do: listed("mcp_trusted", name, false)
  end

  # Only one of the person's Claude Code, and trusted only while it is used.
  defp change(which, %{"name" => name, "on" => "true"}) when which in ["use", "trust"] do
    with {:ok, offers} <- Servers.offered(),
         %{why: nil, named?: named?} <- Enum.find(offers, &(&1.name == name)) do
      case {which, named?} do
        # The name can still be trusted from another time.
        {"use", false} ->
          {["agent"], &Map.put(untrusted(&1, name), "mcp", list(&1, "mcp") ++ [name])}

        {"trust", true} ->
          listed("mcp_trusted", name, true)

        _ ->
          nil
      end
    else
      _ -> nil
    end
  end

  defp change(_event, _params), do: nil

  defp put(key, value), do: {["agent"], fn _ -> %{key => value} end}

  defp values("provider"), do: ["claude", "off"]
  defp values("start"), do: ["confirm", "auto"]
  # Empty: nothing is chosen here, and Claude Code decides.
  defp values("model"), do: ["" | Choice.models()]
  defp values("effort"), do: ["" | Choice.efforts()]
  defp values(_key), do: []

  defp listed(key, name, true), do: {["agent"], &%{key => Enum.uniq(list(&1, key) ++ [name])}}
  defp listed(key, name, false), do: {["agent"], &%{key => without(&1, key, name)}}

  # Who begins or ends to use a server decides anew whether to trust it.
  defp untrusted(table, name) do
    if name in list(table, "mcp_trusted"),
      do: %{"mcp_trusted" => without(table, "mcp_trusted", name)},
      else: %{}
  end

  # Also where somebody wrote it twice.
  defp without(table, key, name), do: Enum.reject(list(table, key), &(&1 == name))

  defp list(table, key), do: listing(table[key])

  defp listing(names) when is_list(names), do: names
  defp listing(_other), do: []

  attr :settings, :map, required: true, doc: "as of `show/1`"
  attr :agent, :map, required: true, doc: "the conversation's snapshot, or `nil`"
  attr :beamtalk, :string, required: true, doc: "the version of the project's Beamtalk, or `nil`"

  def page(assigns) do
    assigns =
      assign(assigns, edit: assigns.settings.why_not == nil and assigns.settings.problem == nil)

    ~H"""
    <section class="settings">
      <div class="title">
        <h1>Settings</h1>
      </div>
      <p :if={@settings.why_not} class="mute">{@settings.why_not}</p>
      <.trouble :if={@settings.problem} phx-no-format>{@settings.problem}. Nothing can be changed here until that is mended in the file.</.trouble>
      <.trouble :if={@settings.error}>{Agent.visible(@settings.error)}</.trouble>
      <%= if @settings.owner? and @settings.problem == nil do %>
        <.agent settings={@settings} edit={@edit} />
        <.asks settings={@settings} edit={@edit} />
        <.connections settings={@settings} edit={@edit} agent={@agent} />
        <.closed settings={@settings} edit={@edit} />
      <% end %>
      <.look />
      <.about settings={@settings} beamtalk={@beamtalk} />
    </section>
    """
  end

  attr :settings, :map, required: true
  attr :edit, :boolean, required: true

  defp agent(assigns) do
    ~H"""
    <h2 class="part">Agent</h2>
    <p :if={@settings.wrong} class="amber small">{Agent.visible(@settings.wrong)}</p>
    <div class="facts">
      <.row title="Agent">
        <.seg
          label="Agent"
          key="provider"
          now={if @settings.provider in [nil, "", "off"], do: "off", else: @settings.provider}
          values={[{"claude", "On"}, {"off", "Off"}]}
          edit={@edit}
        />
        <:note>
          {case {@settings.running?, @settings.provider in [nil, "", "off"]} do
            {false, false} -> "Starts with the next start of the IDE."
            {true, true} -> "Still on until the next start of the IDE."
            _ -> "Counts from the next start of the IDE."
          end}
        </:note>
      </.row>
      <.row title="Claude Code">
        <%= case @settings.claude do %>
          <% {:ok, path} -> %>
            <span class="mono">{path}</span>
          <% {:error, {_reason, why}} -> %>
            <span class="amber">{why}</span>
        <% end %>
        <:note :if={match?({:ok, _}, @settings.claude)}>
          Its sign-in is its own. If it has none, the agent says so at your first question.
        </:note>
      </.row>
      <.row title="Default model">
        <.seg
          label="Default model"
          key="model"
          now={@settings.model || ""}
          values={[{"", "Your account's"} | names(Choice.models())]}
          edit={@edit}
        />
        <:note>Used where the box says <em>Default</em>. From your next message on.</:note>
      </.row>
      <.row title="Default effort">
        <.seg
          label="Default effort"
          key="effort"
          now={@settings.effort || ""}
          values={[{"", "The model's"} | names(Choice.efforts())]}
          edit={@edit}
        />
      </.row>
      <.row title="Longest turn">
        <form class="small-form" phx-submit="settings_minutes" id="settings-minutes">
          <label class="sr" for="settings-minutes-in">Minutes</label>
          <input
            id="settings-minutes-in"
            name="minutes"
            type="text"
            inputmode="numeric"
            size="4"
            value={@settings.minutes}
            placeholder="30"
            disabled={not @edit or IdeConfig.agent_variable("turn_minutes") != nil}
          /> minutes
          <button :if={@edit and !IdeConfig.agent_variable("turn_minutes")} class="btn">Set</button>
        </form>
        <.variable key="turn_minutes" />
        <:note>The time you take to answer doesn't count. From your next message on.</:note>
      </.row>
      <.row title="Start in">
        <.seg
          label="Start in"
          key="start"
          now={to_string(@settings.start)}
          values={[{"confirm", "Asks first"}, {"auto", "Auto"}]}
          edit={@edit}
        />
        <:note>
          <%= if @settings.start == :auto do %>
            <span class="amber">
              Each new conversation can run any command as you, and nobody asks you first.
            </span>
            <.guide to="asks-first-and-auto">What Auto does</.guide>
          <% else %>
            For conversations that begin from now on.
          <% end %>
        </:note>
      </.row>
    </div>
    """
  end

  attr :settings, :map, required: true
  attr :edit, :boolean, required: true

  defp asks(assigns) do
    assigns = assign(assigns, cases: shown(), choices: @choices)

    ~H"""
    <h2 class="part" id="asks">When the agent asks</h2>
    <p :for={unclear <- @settings.unclear} class="amber small">
      The file has <code>{Agent.visible(unclear)}</code>, which means nothing here. So the agent asks.
    </p>
    <div class="facts">
      <.row title="Run and change code">
        <span>In <em>Asks first</em> it asks, in <em>Auto</em> it doesn't.</span>
        <:note>You switch between them in the box, and above for the start.</:note>
      </.row>
      <.row title="After a server of yours was used">
        Auto asks, too, unless you trust the server.
        <:note><a class="link" href="#connections">Connections</a></:note>
      </.row>
      <.row :for={{key, title, risk} <- @cases} title={title}>
        <.seg
          label={title}
          event="settings_may"
          key={key}
          now={to_string(@settings.may[key])}
          values={@choices}
          edit={@edit}
        />
        <:note>{risk}</:note>
      </.row>
    </div>
    """
  end

  attr :settings, :map, required: true
  attr :edit, :boolean, required: true
  attr :agent, :map, required: true

  defp connections(assigns) do
    {wrong, servers} = assigns.settings.servers
    assigns = assign(assigns, wrong: wrong, servers: servers)

    ~H"""
    <h2 class="part" id="connections">Connections</h2>
    <p class="mute small">
      Servers that you added to Claude Code. The agent uses those that you tick, and asks before it
      uses one. What you allowed Claude Code in the terminal doesn't count here.
    </p>
    <p :if={@wrong} class="amber">{Agent.visible(@wrong)}</p>
    <p :if={@wrong == nil and @servers == []}>None yet.</p>
    <div :if={@servers != []} class="facts">
      <div
        :for={server <- @servers}
        class="sec server"
        id={"server-#{:erlang.phash2(server.name)}"}
      >
        <h3>
          <.tick
            event="settings_use"
            name={server.name}
            on={server.named?}
            edit={@edit and (server.named? or server.why == nil)}
          >
            {Agent.visible(server.name)}
          </.tick>
        </h3>
        <div>
          <p :if={server.why} class="amber small">{Agent.visible(server.why)}</p>
          <p :if={server.address} class="small">
            <span class="mono">{server.address}</span>
            <span class="mute">{state(@agent, server)}</span>
          </p>
          <%= if server.named? and (server.why == nil or server.name in @settings.trusted) do %>
            <.tick
              event="settings_trust"
              name={server.name}
              on={server.name in @settings.trusted}
              edit={@edit}
            >
              I trust what's in here
            </.tick>
            <p class="mute small">
              Text from this server is treated like your own: Auto goes on without questions, and what
              you set to <em>Allow</em> stays allowed.
              Leave it off if strangers can write there, as in a public repository on GitHub.
            </p>
          <% end %>
        </div>
      </div>
    </div>
    <p class="mute small">
      To add one, run <code>claude mcp add --transport http --scope user NAME ADDRESS</code>
      in a terminal, then <code>claude mcp login NAME</code>.
      <a class="link" href={Claude.servers_guide()} target="_blank" rel="noopener noreferrer">
        Linear and GitHub, step by step
      </a>
    </p>
    """
  end

  attr :settings, :map, required: true
  attr :edit, :boolean, required: true

  defp closed(assigns) do
    ~H"""
    <h2 class="part">Closed files</h2>
    <p class="mute small">
      Files that the agent may not read. Code that it runs isn't bound by this.
    </p>
    <ul class="patterns">
      <li :for={pattern <- @settings.closed}>
        <code>{if is_binary(pattern), do: Agent.visible(pattern), else: "…"}</code>
        <button
          :if={@edit and is_binary(pattern)}
          type="button"
          class="link"
          phx-click="settings_reopen"
          phx-value-pattern={pattern}
          aria-label={"Take out #{pattern}"}
        >
          Take out
        </button>
      </li>
    </ul>
    <form
      :if={@edit}
      class="small-form"
      phx-submit="settings_close"
      id={"settings-close-#{length(@settings.closed)}"}
    >
      <label class="sr" for="settings-close-in">Pattern, as in .gitignore</label>
      <input
        id="settings-close-in"
        name="pattern"
        type="text"
        placeholder="secrets/** or *.sqlite"
        autocomplete="off"
        spellcheck="false"
      />
      <button class="btn">Add</button>
    </form>
    <details class="def" id="settings-fixed" phx-mounted={JS.ignore_attributes(["open"])}>
      <summary>Always closed</summary>
      <p class="mono small">{Enum.join(ClosedFiles.fixed(), "  ")}</p>
    </details>
    """
  end

  # `look.js` knows what is chosen, and the server doesn't.
  defp look(assigns) do
    ~H"""
    <h2 class="part">Look</h2>
    <div class="facts" id="settings-look" phx-hook="Look" phx-update="ignore">
      <.row title="Colours">
        <div class="seg" role="group" aria-label="Colours">
          <button
            :for={
              {value, label} <- [{"system", "As the system"}, {"light", "Light"}, {"dark", "Dark"}]
            }
            type="button"
            data-look={value}
          >
            {label}
          </button>
        </div>
      </.row>
      <.row title="Text size">
        <div class="seg" role="group" aria-label="Text size">
          <button
            :for={{value, label} <- [{"small", "Small"}, {"normal", "Normal"}, {"large", "Large"}]}
            type="button"
            data-size={value}
          >
            {label}
          </button>
        </div>
        <:note>Kept in this browser, for all your projects.</:note>
      </.row>
    </div>
    """
  end

  attr :settings, :map, required: true
  attr :beamtalk, :string, required: true

  defp about(assigns) do
    ~H"""
    <h2 class="part">About</h2>
    <div class="facts">
      <.row title="IDE">{Application.spec(:bt_attach, :vsn)}</.row>
      <.row :if={@beamtalk} title="The project's Beamtalk">{@beamtalk}</.row>
      <.row :if={@settings[:path]} title="Settings file">
        <span class="mono">{@settings.path}</span>
        <:note>You can change it by hand, too.</:note>
      </.row>
      <.row :if={@settings.sign_in} title="Sign-in">
        <span class="mono">{@settings.sign_in.issuer}</span>
        <:note>Set up in the file, and never changed here.</:note>
      </.row>
    </div>
    """
  end

  attr :title, :string, required: true
  slot :inner_block, required: true
  slot :note

  defp row(assigns) do
    ~H"""
    <div class="sec">
      <h3>{@title}</h3>
      <div class="set">
        <div class="value">{render_slot(@inner_block)}</div>
        <div :for={note <- @note} class="mute small">{render_slot(note)}</div>
      </div>
    </div>
    """
  end

  attr :label, :string, required: true
  attr :event, :string, default: "settings_set"
  attr :key, :string, required: true
  attr :now, :string, required: true
  attr :values, :list, required: true
  attr :edit, :boolean, required: true

  # Not `phx-value-value`: a browser sends the button's own empty `value` instead.
  # A value that somebody wrote by hand and that isn't among the buttons is one more.
  defp seg(assigns) do
    values =
      if List.keymember?(assigns.values, assigns.now, 0),
        do: assigns.values,
        else: assigns.values ++ [{assigns.now, Agent.visible(assigns.now)}]

    variable = if assigns.event == "settings_set", do: IdeConfig.agent_variable(assigns.key)
    assigns = assign(assigns, values: values, off: not assigns.edit or variable != nil)

    ~H"""
    <div class="seg" role="group" aria-label={@label}>
      <button
        :for={{value, label} <- @values}
        type="button"
        class={@now == value && "on"}
        aria-pressed={to_string(@now == value)}
        disabled={@off}
        phx-click={@event}
        phx-value-key={@key}
        phx-value-to={value}
      >
        {label}
      </button>
    </div>
    <.variable :if={@event == "settings_set"} key={@key} />
    """
  end

  attr :key, :string, required: true

  defp variable(assigns) do
    assigns = assign(assigns, :name, IdeConfig.agent_variable(assigns.key))

    ~H"""
    <span :if={@name} class="mute small">
      Set by <code>{@name}</code> in the environment, which wins over the file.
    </span>
    """
  end

  attr :event, :string, required: true
  attr :name, :string, required: true
  attr :on, :boolean, required: true
  attr :edit, :boolean, required: true
  slot :inner_block, required: true

  # No checkbox of the browser: that one shows a click as done, also one that was refused.
  defp tick(assigns) do
    ~H"""
    <button
      type="button"
      class="tick"
      role="checkbox"
      aria-checked={to_string(@on)}
      disabled={not @edit}
      phx-click={@event}
      phx-value-name={@name}
      phx-value-on={to_string(not @on)}
    >
      <span class="box" aria-hidden="true">{if @on, do: "✓"}</span>
      <span>{render_slot(@inner_block)}</span>
    </button>
    """
  end

  attr :to, :string, required: true
  slot :inner_block, required: true

  defp guide(assigns) do
    assigns = assign(assigns, :href, "#{@guide}##{assigns.to}")

    ~H"""
    <a class="link" href={@href} target="_blank" rel="noopener noreferrer">
      {render_slot(@inner_block)}
    </a>
    """
  end

  defp names(names), do: Enum.map(names, &{&1, Agent.named(&1)})

  # One that was taken out stays with the agent until the turn ends.
  defp state(agent, %{name: name, named?: named?}) do
    case {agent && Enum.find(agent.servers, &(&1.name == name)), named?} do
      {%{state: state}, true} ->
        Agent.server_state(state)

      {%{}, false} when agent.status != :idle ->
        "taken out: the agent has it until this turn ends"

      {_none, true} when agent != nil ->
        "from your next message on"

      _ ->
        nil
    end
  end
end
