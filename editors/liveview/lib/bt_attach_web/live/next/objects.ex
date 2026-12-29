# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Objects do
  @moduledoc """
  The Inspector of `/next` (ADR 0169 Decision 1): which actors are running and what
  each of them does, what else has a name in this session, one object with what it
  holds and understands, the process tree and the transcript.

  An object's address is a path: a binding's name (or an actor's pid) and then
  one step per slot, key or position, so the page is found again by walking the
  live objects from the root. Every value is rendered by the workspace, which
  leaves out the secret fields of a value; a value object is therefore shown as
  the workspace prints it and never opened here.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3, update: 3]

  alias BtAttach.DocFormat
  alias BtAttach.Facade
  alias BtAttach.Workspace
  alias BtAttachWeb.Live.Dock.Processes
  alias BtAttachWeb.Live.Inspector.View
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Workspace, as: Work
  alias BtAttachWeb.Live.RequestContext

  # The most rows one object, list or map shows, and the longest one value.
  @rows_shown 200
  @value_shown 2000
  @transcript_kept 500

  # How often what the actors do is read again while it is on the page. An actor
  # announces a change of what it holds, not that it is busy.
  @actors_read_ms 3000

  def init_assigns do
    %{
      names: [],
      actors: [],
      actors_read: false,
      first: [],
      values: %{},
      objects_error: nil,
      object: nil,
      watched: nil,
      stopping: nil,
      object_stale: false,
      sent: nil,
      name_error: nil,
      processes: nil,
      processes_error: nil,
      system_processes: false,
      transcript: []
    }
  end

  # ── What there is ───────────────────────────────────────────────────────────

  @doc "Read the session's names and the running actors."
  def load(%{assigns: %{session_pid: pid}} = socket) do
    ctx = RequestContext.build(socket)
    names = names(Facade.dispatch(:bindings, %{session_pid: pid}, ctx))
    actors = Facade.dispatch(:actors, %{}, ctx)

    case {names, actors} do
      {{:ok, names}, {:ok, rows}} when is_list(rows) ->
        whats = names |> Enum.map(&elem(&1, 1)) |> whats()

        names =
          Enum.zip_with(names, whats, fn {name, term}, what ->
            %{name: name, term: term, what: what}
          end)

        assign(socket, objects_error: nil, names: names, actors: actors(rows, names))

      {{:error, _} = error, _} ->
        assign(socket, objects_error: Code.error_text(error))

      {_, other} ->
        assign(socket, objects_error: Code.error_text(other))
    end
  end

  defp actors(rows, names) do
    named = for %{name: name, term: {_, _, _, pid}} <- names, is_pid(pid), do: {pid, name}

    for %{system: false, pid: pid} = row <- rows do
      %{
        root: String.trim(row.pid_text, "<") |> String.trim_trailing(">"),
        class: to_string(row.class),
        pid: pid,
        name: with({_, name} <- List.keyfind(named, pid, 0), do: name),
        term: {:beamtalk_object, row.class, row.module, pid},
        waiting: Map.get(row, :queue_depth, 0),
        doing: with(:null <- Map.get(row, :doing), do: nil)
      }
    end
  end

  @doc """
  Open the first page: the actors that have something to do come first, and stay
  where they are while they are read again, so that nothing moves under a finger.
  """
  def show_all(socket) do
    first = for actor <- socket.assigns.actors, busy?(actor), do: actor.pid
    socket |> assign(:first, first) |> print_values()
  end

  defp print_values(socket) do
    named = Enum.take(values(socket.assigns.names, socket.assigns.actors), @rows_shown)
    printed = rendered(for value <- named, do: {:term, value.term})
    assign(socket, :values, named |> Enum.map(& &1.name) |> Enum.zip(printed) |> Map.new())
  end

  @doc "The actors as the first page lists them, and how many it leaves out."
  def listed(actors, first) do
    {shown, more} =
      actors |> Enum.sort_by(&{&1.pid not in first, &1.name == nil}) |> Enum.split(@rows_shown)

    {shown, length(more)}
  end

  @doc "The names that the running actors are not listed by: values, and an actor's second name."
  def values(names, actors) do
    listed = MapSet.new(actors, & &1.name)
    Enum.reject(names, &(&1.name in listed))
  end

  @doc "The page of a running actor: by its name when it has one."
  def path(actor), do: Paths.object([actor.name || actor.root])

  defp busy?(actor), do: actor.doing != nil or actor.waiting > 0

  @doc "What an actor does, in a few words."
  def state(%{doing: nil, waiting: 0}), do: "Idle"
  def state(%{doing: doing, waiting: 0}) when doing != nil, do: "Busy"
  def state(%{doing: nil, waiting: count}), do: waiting(count)
  def state(%{waiting: count}), do: "Busy, " <> waiting(count)

  defp waiting(1), do: "1 message waiting"
  defp waiting(count), do: "#{count} messages waiting"

  @doc "The running actor that is on the page, if one is."
  def running(actors, {:beamtalk_object, _, _, pid}), do: Enum.find(actors, &(&1.pid == pid))
  def running(_actors, _term), do: nil

  @doc "Why the page shows what the object held before: it is busy, or an actor on the way to it."
  def from_before(%{busy: true}), do: "It is busy. This is what it held before."

  def from_before(%{busy: actor, name: name}),
    do: "#{actor} is busy. This is what #{name} held before."

  @doc "The name that the session has for the actor `term`, if one: also for a system actor."
  def name_of(names, {:beamtalk_object, _, _, pid}) when is_pid(pid) do
    with %{name: name} <- Enum.find(names, &match?(%{term: {_, _, _, ^pid}}, &1)), do: name
  end

  def name_of(_names, _term), do: nil

  @doc "Read what the actors do again, every few seconds as long as it is on the page."
  def follow(%{assigns: %{actors_read: false}} = socket) do
    if Phoenix.LiveView.connected?(socket) do
      Process.send_after(self(), :next_actors, @actors_read_ms)
      assign(socket, :actors_read, true)
    else
      socket
    end
  end

  def follow(socket), do: socket

  @doc "The next of these reads; it is the last one when the page has changed."
  def read_actors(socket) do
    socket = assign(socket, :actors_read, false)

    if socket.assigns.place in [:objects, :object] and socket.assigns.session_pid != nil,
      do:
        socket
        |> load_actors()
        |> print_missing()
        |> read_waiting()
        |> read_numbers()
        |> follow(),
      else: socket
  end

  # Without the names, which announce their changes: they bring what they hold along.
  defp load_actors(%{assigns: %{names: names}} = socket) do
    case Facade.dispatch(:actors, %{}, RequestContext.build(socket)) do
      {:ok, rows} when is_list(rows) -> assign(socket, :actors, actors(rows, names))
      _ -> socket
    end
  end

  # The name of an actor that stopped goes over to the values, which have a text.
  defp print_missing(%{assigns: %{place: :objects} = assigns} = socket) do
    shown = assigns.names |> values(assigns.actors) |> Enum.take(@rows_shown)

    if Enum.all?(shown, &is_map_key(assigns.values, &1.name)),
      do: socket,
      else: print_values(socket)
  end

  defp print_missing(socket), do: socket

  # What a busy actor holds, once it is free.
  defp read_waiting(%{assigns: %{object: %{busy: busy, path: path}}} = socket) when busy != false,
    do: show(socket, path)

  defp read_waiting(socket), do: socket

  # Memory and reductions go on changing while the actor holds the same.
  defp read_numbers(%{assigns: %{object: %{numbers: _, term: term} = object}} = socket),
    do: assign(socket, :object, %{object | numbers: numbers(term, RequestContext.build(socket))})

  defp read_numbers(socket), do: socket

  # What the process of an actor uses, in words. The actor itself is not asked, so
  # this also works while it is busy.
  defp numbers({:beamtalk_object, _, _, pid} = term, ctx) when is_pid(pid) do
    case Facade.dispatch(:pid_stats, %{term: term}, ctx) do
      {:ok, stats} when is_map(stats) ->
        reductions = View.stat_reductions(stats)

        Enum.filter(
          [memory(stats["memory_bytes"]), reductions && "#{reductions} reductions"],
          & &1
        )

      _ ->
        []
    end
  end

  defp numbers(_term, _ctx), do: []

  defp memory(bytes) when is_integer(bytes) and bytes < 1024, do: "#{bytes} bytes of memory"

  defp memory(bytes) when is_integer(bytes) and bytes < 1024 * 1024,
    do: "#{Float.round(bytes / 1024, 1)} KB of memory"

  defp memory(bytes) when is_integer(bytes),
    do: "#{Float.round(bytes / 1024 / 1024, 1)} MB of memory"

  defp memory(_none), do: nil

  # A leading underscore marks a name the session made itself (`_error`).
  defp names(bindings) when is_list(bindings),
    do: {:ok, Enum.reject(bindings, fn {name, _} -> String.starts_with?(name, "_") end)}

  defp names({:error, _} = error), do: error
  defp names(other), do: {:error, {:unexpected_reply, other}}

  # What each term is, in a word: its class, or its kind when nobody can say.
  defp whats(terms) do
    unknown = for term <- terms, class(term) == nil, do: term
    names = unknown |> Workspace.class_names() |> then(&Enum.zip(unknown, &1)) |> Map.new()
    Enum.map(terms, &(class(&1) || names[&1] || View.scalar_kind(&1)))
  end

  # ── One object ──────────────────────────────────────────────────────────────

  @doc "Show the object at `path`, and follow its changes when it is an actor."
  def show(socket, path) do
    socket =
      if match?(%{path: ^path}, socket.assigns.object),
        do: socket,
        else: assign(socket, sent: nil, name_error: nil)

    case reach(socket, path, 2) do
      {socket, {:ok, term, through}} ->
        if ended?(socket, term),
          do: ended(socket, path, term),
          else: socket |> assign(:object, describe(socket, path, term, through)) |> watch(term)

      {socket, :gone} ->
        ended(socket, path, nil)

      {socket, {:busy, actor, name, through}} ->
        show_busy(socket, path, actor, name, through)
    end
  end

  # A name, and what holds an actor, keep it when it has ended. The list of actors on the page
  # can be from before that. `pid_stats` refuses every pid that isn't a running actor of the
  # project, a running system actor too; `supervision` tells a process that is gone. Neither
  # knows about an actor of another node than the workspace's.
  defp ended?(%{assigns: %{session_pid: session}} = socket, {:beamtalk_object, _, _, pid} = term)
       when is_pid(pid) and node(pid) == node(session) do
    ctx = RequestContext.build(socket)

    case Facade.dispatch(:pid_stats, %{term: term}, ctx) do
      {:ok, stats} -> stats["alive"] == false
      _ -> Facade.dispatch(:supervision, %{term: term}, ctx) == {:error, :not_inspectable}
    end
  end

  defp ended?(_socket, _term), do: false

  # `ended` is what is known of a crash, and `what` its class: also of one that ended without
  # an error, if it was on the page before.
  defp ended(socket, [root | _] = path, term) do
    pid = if term, do: term |> pid() |> Work.pid_text(), else: "<#{root}>"

    # Only a pid on its own says which actor is gone: a step or a name can lead elsewhere by
    # now, while the actor that was here runs on.
    was =
      case {path, bare(pid), socket.assigns.object} do
        {[_], <<_::binary>>, %{path: ^path, actor: true, what: what}} -> what
        {[_], <<_::binary>>, %{path: ^path, gone: true} = shown} -> shown[:what]
        _ -> nil
      end

    crash = Crashes.find(socket.assigns.crashes, pid)
    object = %{path: path, gone: true, ended: crash, what: class(term) || was, pid: bare(pid)}
    socket |> assign(:object, object) |> watch(nil)
  end

  # `0.971.0`, and nil for the name of something that isn't there.
  defp bare(text) do
    case Regex.run(~r/\A<(\d+\.\d+\.\d+)>\z/, text) do
      [_, pid] -> pid
      nil -> nil
    end
  end

  # `name` is the step of `path` that leads to the busy actor. `busy` of the object is
  # `true` for the object itself, and that name for an actor on the way to it.
  defp show_busy(socket, path, %{pid: pid, term: term}, name, through) do
    shown = socket.assigns.object

    cond do
      match?(%{path: ^path, gone: false}, shown) and pid in shown.through ->
        assign(socket, :object, %{shown | busy: length(through) == length(path) or name})

      length(through) == length(path) ->
        unread = {[], "It is busy, so what it holds cannot be read yet."}
        object = %{describe(socket, path, term, through, unread) | busy: true}
        socket |> assign(:object, object) |> watch(term)

      true ->
        socket
        |> assign(:object, %{path: path, gone: true, busy: true, waits_for: name})
        |> watch(nil)
    end
  end

  # An actor answers what it holds between two messages, so a busy one is not asked,
  # wherever on the path it is: the page would wait, and so would one more message in
  # the queue of an actor that is stuck. One that is only at work is free in a moment.
  defp reach(socket, path, tries) do
    case walk(socket, path) do
      {:busy, _, _, _} when tries > 0 ->
        Process.sleep(30)
        socket |> load_actors() |> reach(path, tries - 1)

      found ->
        {socket, found}
    end
  end

  def leave(socket), do: socket |> assign(object: nil, sent: nil, name_error: nil) |> watch(nil)

  # The object at the end of the path, with what is on the way: a pid, or nil, a step.
  defp walk(socket, [root | steps]) do
    with {:ok, term} <- root(socket.assigns, root), do: walk(socket, term, root, steps, [])
  end

  defp walk(socket, term, name, steps, through) do
    through = [pid(term) | through]

    case {running(socket.assigns.actors, term), steps} do
      {%{doing: doing} = actor, _} when doing != nil ->
        {:busy, actor, name, through}

      {_, []} ->
        {:ok, term, through}

      {_, [step | steps]} ->
        case Enum.find(elem(parts(socket, term), 0), &(&1.name == step)) do
          %{term: next, open: true} -> walk(socket, next, step, steps, through)
          _ -> :gone
        end
    end
  end

  defp root(%{names: names, actors: actors}, root) do
    case Enum.find(names, &(&1.name == root)) || Enum.find(actors, &(&1.root == root)) do
      %{term: term} -> {:ok, term}
      nil -> :gone
    end
  end

  @doc "`path` from the name of the actor it starts at, when it has one."
  def by_name(%{names: names, actors: actors}, [root | steps] = path) do
    with %{pid: pid} <- Enum.find(actors, &(&1.root == root)),
         %{name: name} <-
           Enum.find(names, &match?(%{term: {:beamtalk_object, _, _, ^pid}}, &1)) do
      [name | steps]
    else
      _ -> path
    end
  end

  defp describe(socket, path, term, through),
    do: describe(socket, path, term, through, parts(socket, term))

  defp describe(socket, [root | _] = path, term, through, {parts, note}) do
    values = parts |> Enum.map(& &1.shown) |> rendered()
    named = Enum.frequencies_by(parts, & &1.name)
    [what] = whats([term])

    %{
      path: path,
      gone: false,
      busy: false,
      through: through,
      term: term,
      about: about(socket, term, what),
      crumbs: crumbs(path),
      name: List.last(path),
      what: what,
      actor: match?({:beamtalk_object, _, _, pid} when is_pid(pid), term),
      numbers: numbers(term, RequestContext.build(socket)),
      # Only a name can be written in front of a message, so a message can be
      # sent to a named object and not to one reached some other way.
      receiver:
        if(match?([_], path) and Enum.any?(socket.assigns.names, &(&1.name == root)), do: root),
      printed: if(parts == [] and pid(term) == nil, do: [{:term, term}] |> rendered() |> hd()),
      rows:
        Enum.zip_with(parts, values, fn part, value ->
          %{
            name: part.name,
            value: value,
            term: part.term,
            # A child of a supervisor that isn't running is only a text.
            # Nor is there anything to ask about at a field that was declared secret. Two
            # keys can show the same, and the name wouldn't say which one is meant.
            asks:
              (part.open or match?({:term, _}, part.shown)) and
                not Workspace.redacted?(part.term) and named[part.name] == 1,
            to: if(part.open, do: Paths.object(path ++ [part.name]))
          }
        end),
      note: note
    }
  end

  # What does not change with every message to the object: read once a visit.
  defp about(
         %{assigns: %{object: %{what: class, term: shown, about: about}}} = socket,
         term,
         class
       ) do
    if pid(shown) == pid(term),
      do: about,
      else: about(assign(socket, :object, nil), term, class)
  end

  defp about(socket, term, class) do
    ctx = RequestContext.build(socket)

    %{
      known: class(term) != nil or Enum.any?(socket.assigns.rows, &(&1["name"] == class)),
      doc: class_doc(class, ctx),
      messages: Code.messages(socket.assigns.rows, class, ctx),
      supervisor: supervisor(term, ctx)
    }
  end

  # The first paragraph of the class's comment: what it is for.
  defp class_doc(class, ctx) do
    case Facade.dispatch(:browse_class_definition, %{class: class}, ctx) do
      {:value, %{"comment" => comment}} when is_binary(comment) ->
        comment
        |> String.trim()
        |> String.split(~r/\n\s*\n/, parts: 2)
        |> hd()
        |> DocFormat.to_html()

      _ ->
        nil
    end
  end

  defp supervisor({:beamtalk_object, _, _, pid} = term, ctx) when is_pid(pid) do
    case Facade.dispatch(:supervision, %{term: term}, ctx) do
      {:ok, %{supervisor: nil}} -> "No supervisor."
      {:ok, %{supervisor: supervisor}} -> "Supervised by #{supervisor}."
      _ -> nil
    end
  end

  defp supervisor(_term, _ctx), do: nil

  defp pid({:beamtalk_object, _, _, pid}), do: pid
  defp pid(_term), do: nil

  @doc """
  Whether an answer could take the place of the object it came from: a value, unlike
  an actor, never changes, so `c add: 1` answers another one and leaves `c` as it was.
  """
  def new_value?(%{actor: false, receiver: name} = object, %{answer: {:ok, answer, what}} = sent)
      when name != nil,
      # Only while the name still means the object that was asked.
      do: sent.to === object.term and answer !== object.term and what == object.what

  def new_value?(_object, _sent), do: false

  @doc "What came back from a message to the object on the page."
  def sent(socket, outcome, message, answer) do
    answer = with {:ok, term} <- answer, do: {:ok, term, [term] |> whats() |> hd()}
    sent = %{code: message, answer: answer, to: socket.assigns.object[:term]}
    assign(socket, :sent, Map.merge(outcome, sent))
  end

  @doc "Tell below that answer that an actor has ended with an error (`Crashes`)."
  def crashed(%{assigns: %{sent: nil}} = socket, _crashed), do: socket
  def crashed(socket, crashed), do: update(socket, :sent, &Map.put(&1, :crashed, crashed))

  @doc "Give the answer the name of the object it came from."
  def keep_answer(%{assigns: %{object: object, sent: sent}} = socket) do
    if object != nil and sent != nil and new_value?(object, sent) do
      {:ok, answer, _what} = sent.answer
      name(socket, object.receiver, answer)
    else
      socket
    end
  end

  @doc """
  Give the actor on the page a name, and answer the name when it has it. A name that
  means something else is refused: that may have no other name.
  """
  def name_actor(%{assigns: %{object: %{actor: true, receiver: nil, term: term}}} = socket, name) do
    name = String.trim(name)

    case Enum.find(socket.assigns.names, &(&1.name == name)) do
      nil ->
        socket = name(socket, name, term)
        {socket, if(socket.assigns.name_error == nil, do: name)}

      %{term: ^term} ->
        {socket, name}

      _other ->
        {assign(socket, :name_error, "#{name} already means something else here."), nil}
    end
  end

  def name_actor(socket, _name), do: {socket, nil}

  defp name(%{assigns: %{session_pid: pid}} = socket, name, term) do
    ctx = RequestContext.build(socket)

    case Facade.dispatch(:name_term, %{session_pid: pid, name: name, term: term}, ctx) do
      :ok -> socket |> assign(:name_error, nil) |> refresh()
      other -> assign(socket, :name_error, Code.error_text(other))
    end
  end

  @doc """
  The object on the page, or what it holds under the name `slot`, to ask the agent about it:
  the object itself, what it is, how one gets to it, and the pid of an actor as the workspace
  prints it. Nil if there is none.
  """
  @spec pointed(map(), String.t() | nil) ::
          %{term: term(), what: String.t(), from: String.t(), pid: String.t() | nil} | nil
  def pointed(%{object: %{gone: false} = object} = assigns, nil),
    do: pointed(assigns, object.term, object.what, object.path)

  def pointed(%{object: %{gone: false, rows: rows, path: path}} = assigns, slot) do
    case Enum.find(rows, &(&1.name == slot)) do
      %{term: term, asks: true} ->
        pointed(assigns, term, [term] |> whats() |> hd(), path ++ [slot])

      _ ->
        nil
    end
  end

  def pointed(_assigns, _slot), do: nil

  defp pointed(%{actors: actors}, term, what, path) do
    actor = running(actors, term)
    %{term: term, what: what, from: Enum.join(path, " / "), pid: actor && "<#{actor.root}>"}
  end

  defp crumbs(path) do
    for n <- 1..(length(path) - 1)//1 do
      steps = Enum.take(path, n)
      %{label: List.last(steps), to: Paths.object(steps)}
    end
  end

  defp class({tag, class, _, _}) when tag in [:beamtalk_object, :beamtalk_supervisor],
    do: to_string(class)

  defp class(%{:"$beamtalk_class" => class}), do: to_string(class)
  defp class(_term), do: nil

  # The parts of a term as `{[%{name, term, shown, open}], note}`: slots of an
  # actor, children of a supervisor, entries of a map, elements of a list.
  # `shown` is `{:term, term}`, or `{:printed, text}` for what is text already.
  defp parts(socket, term) do
    cond do
      Workspace.inspectable?(term) ->
        case Facade.dispatch(:inspect, %{term: term}, RequestContext.build(socket)) do
          {:ok, {:supervisor_children, [], _cut}} ->
            {[], "It has no children."}

          {:ok, {:supervisor_children, rows, cut}} ->
            {for(
               row <- View.supervisor_child_rows(rows),
               do: %{
                 name: row.name,
                 term: row.term,
                 shown: {:printed, row.value},
                 open: row.drillable
               }
             ), if(cut, do: "There are more; the list is cut.")}

          {:ok, fields} when is_map(fields) ->
            fields
            |> Enum.map(fn {key, value} -> {to_string(key), value} end)
            |> cut(map_size(fields))

          other ->
            {[], "It could not be read: " <> Code.error_text(other)}
        end

      match?(%{:"$beamtalk_class" => _}, term) ->
        {[], nil}

      is_map(term) and not is_struct(term) and term != %{} ->
        entries = Enum.take(term, @rows_shown)
        keys = entries |> Enum.map(&{:term, elem(&1, 0)}) |> rendered()

        keys
        |> Enum.zip_with(entries, fn key, {_, value} -> {key, value} end)
        |> cut(map_size(term))

      is_list(term) and term != [] and not List.improper?(term) ->
        term
        |> Enum.take(@rows_shown)
        |> Enum.with_index(1)
        |> Enum.map(fn {value, n} -> {Integer.to_string(n), value} end)
        |> cut(length(term), :in_order)

      true ->
        {[], nil}
    end
  end

  defp cut(pairs, count, order \\ :by_name) do
    pairs = if order == :by_name, do: Enum.sort_by(pairs, &elem(&1, 0)), else: pairs

    parts =
      for {name, value} <- Enum.take(pairs, @rows_shown),
          do: %{name: name, term: value, shown: {:term, value}, open: opens?(value)}

    {parts, if(count > @rows_shown, do: "The first #{@rows_shown} of #{count}.")}
  end

  defp opens?(%{:"$beamtalk_class" => _}), do: false
  defp opens?(value) when is_map(value), do: value != %{} and not is_struct(value)
  defp opens?(value) when is_list(value), do: value != [] and not List.improper?(value)
  defp opens?(value), do: Workspace.inspectable?(value)

  # The text of each `shown`, in order. Every term is printed by the workspace, in
  # one round trip. Each value carries its own tag, because a user's term can
  # look like anything, a tagged tuple included.
  defp rendered(shown) do
    printed = Workspace.render_terms(for {:term, term} <- shown, do: term)

    {texts, []} =
      Enum.map_reduce(shown, printed, fn
        {:printed, text}, rest -> {text, rest}
        {:term, _term}, [text | rest] -> {shorten(text), rest}
      end)

    texts
  end

  defp shorten(text) do
    if String.length(text) > @value_shown,
      do: String.slice(text, 0, @value_shown) <> " … (cut)",
      else: text
  end

  @doc "Ask whether to stop the actor on the page, and say what that does."
  def ask_stop(%{assigns: %{object: %{actor: true}, watched: term}} = socket) when term != nil do
    says =
      case Facade.dispatch(:supervision, %{term: term}, RequestContext.build(socket)) do
        {:ok, known} -> by_name(known.name) ++ by_supervisor(known)
        _ -> ["Whether a supervisor starts it again could not be read."]
      end

    assign(socket, :stopping, Enum.join(["What it holds is lost." | says], " "))
  end

  def ask_stop(socket), do: socket

  defp by_name(nil), do: []

  defp by_name(name),
    do: ["It is registered as #{name}: messages sent to that name fail until it is taken again."]

  defp by_supervisor(%{supervisor: nil}), do: ["No supervisor starts it again."]

  defp by_supervisor(%{supervisor: supervisor, starts_again: true}),
    do: ["Its supervisor, #{supervisor}, starts a new one at once."]

  defp by_supervisor(%{supervisor: supervisor, starts_again: false}),
    do: ["Its supervisor, #{supervisor}, does not start it again."]

  defp by_supervisor(%{supervisor: supervisor}),
    do: ["#{supervisor} supervises it, and did not say whether it starts a new one."]

  def keep(socket), do: assign(socket, :stopping, nil)

  @doc "Stop the actor that the question on the page is about."
  def stop(
        %{
          assigns: %{
            stopping: asked,
            object: %{actor: true, path: path, what: what},
            watched: term
          }
        } = socket
      )
      when asked != nil and term != nil do
    socket = assign(socket, :stopping, nil)

    case Facade.dispatch(:kill, %{term: term}, RequestContext.build(socket)) do
      :ok ->
        pid = term |> pid() |> Work.pid_text() |> bare()
        object = %{path: path, gone: true, what: what, pid: pid}
        socket |> watch(nil) |> load() |> assign(:object, object)

      other ->
        update(socket, :object, &%{&1 | note: "It still runs: " <> Code.error_text(other)})
    end
  end

  def stop(socket), do: socket

  # ── Following an actor ──────────────────────────────────────────────────────

  defp watch(%{assigns: %{watched: watched}} = socket, term) do
    term = if match?({:beamtalk_object, _, _, pid} when is_pid(pid), term), do: term

    if term == watched do
      socket
    else
      ctx = RequestContext.build(socket)
      # A question about stopping it is about the object that was here.
      socket = assign(socket, :stopping, nil)
      if watched, do: Facade.dispatch(:unsubscribe_object, %{term: watched, pid: self()}, ctx)
      # Best effort: without the push the page still shows the object, and is read
      # again on every visit and after every message sent from it.
      if term, do: Facade.dispatch(:subscribe_object, %{term: term, pid: self()}, ctx)
      assign(socket, :watched, term)
    end
  end

  @doc """
  An actor changed. A burst of changes reads the object again once: the first
  one asks this process for a `:next_object` message, the rest are dropped.
  """
  def changed(%{assigns: %{watched: {_, _, _, pid}, object_stale: false}} = socket, pid) do
    Process.send_after(self(), :next_object, 100)
    assign(socket, :object_stale, true)
  end

  def changed(socket, _pid), do: socket

  @doc """
  Read the names, the actors and the object on the page again. News can still come
  in after the session died; then there is nothing to read.
  """
  def refresh(%{assigns: %{session_pid: nil}} = socket), do: assign(socket, :object_stale, false)

  def refresh(socket) do
    socket = socket |> assign(:object_stale, false) |> load()

    case socket.assigns do
      %{object: %{path: path}} -> show(socket, path)
      %{place: :objects} -> print_values(socket)
      _ -> socket
    end
  end

  # ── Processes ───────────────────────────────────────────────────────────────

  def load_processes(%{assigns: %{system_processes: system?}} = socket) do
    ctx = RequestContext.build(socket)

    reply =
      if system?,
        do: Facade.dispatch(:processes_system, %{}, ctx),
        else: Facade.dispatch(:processes, %{}, ctx)

    case reply do
      {:ok, rows, cut} when is_list(rows) ->
        roots = Map.new(socket.assigns.actors, &{"<#{&1.root}>", &1.root})

        processes =
          for row <- Processes.tree_rows(rows) do
            pid = Processes.pid_text(row)
            root = Map.get(roots, pid)

            %{
              name: Processes.label(row),
              class: row["class"] || row["kind"],
              pid: pid,
              depth: row["depth"],
              to: root && Paths.object([root])
            }
          end

        assign(socket, processes: %{rows: processes, cut: cut == true}, processes_error: nil)

      other ->
        assign(socket, processes: nil, processes_error: Code.error_text(other))
    end
  end

  # ── Transcript ──────────────────────────────────────────────────────────────

  @doc "Add `text` and every line already waiting in the mailbox, in one render."
  def transcript(socket, text) do
    lines = drain([to_string(text)], 1)
    update(socket, :transcript, &Enum.take(&1 ++ lines, -@transcript_kept))
  end

  defp drain(lines, count) when count >= @transcript_kept, do: Enum.reverse(lines)

  defp drain(lines, count) do
    receive do
      {:transcript_output, text} -> drain([to_string(text) | lines], count + 1)
    after
      0 -> Enum.reverse(lines)
    end
  end
end
