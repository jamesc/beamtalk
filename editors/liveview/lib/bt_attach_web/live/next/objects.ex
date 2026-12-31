# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Objects do
  @moduledoc """
  The Inspector of `/next` (ADR 0169 Decision 1): what runs and what needs a look
  (`Running`), what has a name in this session, one object with what it holds and
  understands, and the transcript.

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
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Crashes
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Next.Running
  alias BtAttachWeb.Live.Next.Workspace, as: Work
  alias BtAttachWeb.Live.ProcessTree
  alias BtAttachWeb.Live.RequestContext
  alias BtAttachWeb.Live.Values

  # The most rows one object, list or map shows, and the longest one value.
  @rows_shown 200
  @value_shown 2000
  @transcript_kept 500

  # What was sent and named on a page belongs to that page.
  @untouched [sent: nil, name_typed: nil, name_error: nil, name_taken: nil]

  # How often what the actors do is read again while it is on the page. An actor
  # announces a change of what it holds, not that messages wait for it.
  @actors_read_ms 3000
  # After a change of what the actor on the page holds, how long others are collected.
  @object_read_ms 100
  # A read goes over every process of the project's node. The pause before the next one is
  # this many times as long as the last one took, so that a big project is read less often:
  # about a twentieth of the time, and a tenth while an actor keeps changing. It is more for
  # a read of over 3 s, by the limit below, and while the page is on a busy actor, for which
  # one round can read up to three times.
  @actors_pause 20
  @object_pause 10
  # But no longer than this, so that the page follows again soon after a workspace that
  # didn't answer in time.
  @longest_pause_ms 60_000

  def init_assigns do
    %{
      names: [],
      # What runs, and of that the project's actors.
      what_runs: Running.nothing(),
      actors: [],
      actors_read: false,
      # How long the last read of what runs took, in milliseconds.
      actors_took: 0,
      # The lines of the tree that aren't as they are at first, and what is searched in it.
      runs_flipped: MapSet.new(),
      runs_q: "",
      objects_error: nil,
      object: nil,
      watched: nil,
      stopping: nil,
      object_stale: false,
      sent: nil,
      # What was typed as a name, so that it stays there when it isn't taken.
      name_typed: nil,
      name_error: nil,
      # A name that means another object, until the person says whether to replace it.
      name_taken: nil,
      system_processes: false,
      transcript: []
    }
  end

  # ── What there is ───────────────────────────────────────────────────────────

  @doc "Read the session's names and what runs."
  # Something clicked can be on its way when the session goes. The page is read again with a new one.
  def load(%{assigns: %{session_pid: nil}} = socket), do: socket
  def load(socket), do: timed(socket, &load_all/1)

  # Also of a read that failed: a workspace that can't keep up is not asked more often.
  defp timed(socket, read) do
    from = System.monotonic_time(:millisecond)
    socket = read.(socket)
    assign(socket, :actors_took, System.monotonic_time(:millisecond) - from)
  end

  defp load_all(%{assigns: %{session_pid: pid}} = socket) do
    case names(Facade.dispatch(:bindings, %{session_pid: pid}, RequestContext.build(socket))) do
      {:ok, names} ->
        whats = names |> Enum.map(&elem(&1, 1)) |> whats()

        names =
          Enum.zip_with(names, whats, fn {name, term}, what ->
            %{name: name, term: term, what: what}
          end)

        case load_running(socket, names) do
          {:ok, socket} -> assign(socket, objects_error: nil, names: names)
          {:error, error} -> assign(socket, objects_error: error)
        end

      error ->
        assign(socket, objects_error: Code.error_text(error))
    end
  end

  defp load_running(socket, names) do
    case what_runs(socket, names) do
      {:ok, running} ->
        {:ok, assign(socket, what_runs: running, actors: Running.actors(running))}

      other ->
        {:error, Code.error_text(other)}
    end
  end

  @doc "How long to wait before `what` is read again, in milliseconds, if the last read took `took`."
  def pause(:actors, took), do: pause(@actors_read_ms, @actors_pause, took)
  def pause(:object, took), do: pause(@object_read_ms, @object_pause, took)

  defp pause(shortest, times, took),
    do: (times * took) |> max(shortest) |> min(@longest_pause_ms)

  defp what_runs(%{assigns: %{role: role, system_processes: system?} = before} = socket, names) do
    seen = %{seen: before.what_runs.seen}
    ctx = RequestContext.build(socket)
    # An actor with several names is called by the first one.
    named =
      for %{name: name, term: {_, _, _, pid}} <- Enum.reverse(names), is_pid(pid), do: {pid, name}

    named = Map.new(named)

    reply =
      if system? and role == :owner,
        do: Facade.dispatch(:running_system, seen, ctx),
        else: Facade.dispatch(:running, seen, ctx)

    case reply do
      {:ok, said} ->
        {:ok, Running.read(said, named)}

      {:error, :workspace_too_old} ->
        with {:ok, rows} when is_list(rows) <- Facade.dispatch(:actors, %{}, ctx),
             do: {:ok, Running.read_actors(rows, named)}

      other ->
        other
    end
  end

  # ── The list ────────────────────────────────────────────────────────────────

  @doc "Search the list for `q`."
  def find(socket, q),
    do:
      socket
      |> assign(:runs_q, q)
      |> update(:runs_flipped, &Running.search_again/1)

  @doc "Fold or unfold a line of the tree."
  def toggle(%{assigns: %{runs_q: q}} = socket, key),
    do: update(socket, :runs_flipped, &Running.flip(&1, key, q))

  @doc "List what the runtime itself runs, too, or no longer."
  def toggle_system(%{assigns: %{session_pid: nil}} = socket), do: socket

  def toggle_system(socket),
    do: socket |> update(:system_processes, &(not &1)) |> load_actors()

  # Unfold what hides the actor on the page.
  defp reveal(%{assigns: %{object: object, what_runs: running}} = socket) do
    case Running.on_page(object) do
      nil -> socket
      pid -> update(socket, :runs_flipped, &Running.reveal(running, &1, pid))
    end
  end

  @doc "The running actor that is on the page, if one is."
  def running(actors, {:beamtalk_object, _, _, pid}), do: Enum.find(actors, &(&1.pid == pid))
  def running(_actors, _term), do: nil

  @doc """
  Why the page shows what the object held before: it takes no message now, or an actor on the
  way to it doesn't.
  """
  def from_before(%{busy: true}),
    do: "It takes no message at the moment. This is what it held before."

  def from_before(%{busy: actor, name: name}),
    do: "#{actor} takes no message at the moment. This is what #{name} held before."

  @doc "The name that the session has for `term`, if one."
  def name_of(names, {_, _, _, pid}) when is_pid(pid) do
    with %{name: name} <- Enum.find(names, &match?(%{term: {_, _, _, ^pid}}, &1)), do: name
  end

  def name_of(names, term) do
    with %{name: name} <- Enum.find(names, &(&1.term === term)), do: name
  end

  @doc "A name for an object that is a `what`, which means nothing yet: `gitClone`, `gitClone2`."
  def new_name(names, what) do
    base =
      case Regex.run(~r/\A[A-Za-z]\w*/, what) do
        [<<first::binary-size(1), rest::binary>>] -> String.downcase(first) <> rest
        nil -> "it"
      end

    taken = ~w(self super true false nil) ++ Enum.map(names, & &1.name)

    [base]
    |> Stream.concat(Stream.map(Stream.iterate(2, &(&1 + 1)), &"#{base}#{&1}"))
    |> Enum.find(&(&1 not in taken))
  end

  @doc "Read what runs again, every few seconds as long as the list is there."
  def follow(%{assigns: %{actors_read: false}} = socket) do
    if Phoenix.LiveView.connected?(socket) do
      pause = pause(:actors, socket.assigns.actors_took)
      Process.send_after(self(), :next_actors, pause)
      assign(socket, :actors_read, true)
    else
      socket
    end
  end

  def follow(socket), do: socket

  @doc "The next of these reads; it is the last one when the page has changed."
  def read_actors(socket) do
    socket = assign(socket, :actors_read, false)

    if socket.assigns.view == :objects and socket.assigns.session_pid != nil,
      do: socket |> load_actors() |> read_waiting() |> read_numbers() |> follow(),
      else: socket
  end

  # Without the names, which announce their changes: they bring what they hold along. After an
  # error all of it is read, so that the error goes once the workspace answers again.
  defp load_actors(%{assigns: %{objects_error: error}} = socket) when error != nil,
    do: load(socket)

  defp load_actors(%{assigns: %{names: names}} = socket) do
    timed(socket, fn socket ->
      case load_running(socket, names) do
        {:ok, socket} -> socket
        # The overview says it, and not that all is well with what is known from before.
        {:error, error} -> assign(socket, :objects_error, error)
      end
    end)
  end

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
        memory = stats["memory_bytes"]
        reductions = Values.stat_reductions(stats)

        Enum.filter(
          [
            memory && Running.size(memory) <> " of memory",
            reductions && "#{reductions} reductions"
          ],
          & &1
        )

      _ ->
        []
    end
  end

  defp numbers(_term, _ctx), do: []

  # A leading underscore marks a name the session made itself (`_error`).
  defp names(bindings) when is_list(bindings),
    do: {:ok, Enum.reject(bindings, fn {name, _} -> String.starts_with?(name, "_") end)}

  defp names({:error, _} = error), do: error
  defp names(other), do: {:error, {:unexpected_reply, other}}

  # What each term is, in a word: its class, or its kind when nobody can say.
  defp whats(terms) do
    unknown = for term <- terms, class(term) == nil, do: term
    names = unknown |> Workspace.class_names() |> then(&Enum.zip(unknown, &1)) |> Map.new()
    Enum.map(terms, &(class(&1) || names[&1] || Values.scalar_kind(&1)))
  end

  # ── One object ──────────────────────────────────────────────────────────────

  @doc """
  Show the object at `path`, and follow its changes when it is an actor. The list is unfolded
  where it is when the page is opened, and stays as it is while the page is read again.
  """
  def show(socket, path) do
    if match?(%{path: ^path}, socket.assigns.object),
      do: read_object(socket, path),
      else: socket |> assign(@untouched) |> read_object(path) |> reveal()
  end

  defp read_object(socket, path) do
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

    family =
      case socket.assigns.object do
        %{family: %{id: ^pid} = family} -> family
        _ -> nil
      end

    object = %{
      path: path,
      gone: true,
      ended: Crashes.find(socket.assigns.crashes, pid),
      what: class(term) || was,
      pid: bare(pid),
      family: family
    }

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
        unread = {[], "It takes no message at the moment, so what it holds cannot be read yet."}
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

  def leave(socket), do: socket |> assign(@untouched) |> assign(:object, nil) |> watch(nil)

  # The object at the end of the path, with what is on the way: a pid, or nil, a step.
  defp walk(socket, [root | steps]) do
    with {:ok, term} <- root(socket.assigns, root), do: walk(socket, term, root, steps, [])
  end

  defp walk(socket, term, name, steps, through) do
    through = [process(term) | through]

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

  # Also a supervisor, which has a page and is no actor.
  defp root(%{names: names, what_runs: %{rows: rows}}, root) do
    case Enum.find(names, &(&1.name == root)) ||
           Enum.find(rows, &(&1.root == root and &1.term != nil)) do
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
      family: Running.family(socket.assigns.what_runs, pid(term)),
      self: self_is(term, what),
      numbers: numbers(term, RequestContext.build(socket)),
      # The name of the session that is the address of this page. Without one a message goes
      # to the object all the same.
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

  # What `self` is in a message to it, for the completion.
  defp self_is({:"$beamtalk_class", class}, _what), do: %{class: to_string(class), side: "class"}
  defp self_is(_term, what), do: %{class: what, side: "instance"}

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

  defp process({:beamtalk_supervisor, _, _, pid}), do: pid
  defp process(term), do: pid(term)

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
  Give the object on the page a name in the session. A name that means another object is not
  replaced before the person says so (`replace_name/1`): that may have no other name.
  """
  def name_object(%{assigns: %{object: %{gone: false, term: term}}} = socket, name) do
    name = String.trim(name)
    socket = assign(socket, :name_typed, name)

    case Enum.find(socket.assigns.names, &(&1.name == name)) do
      %{term: other, what: what} when other !== term ->
        assign(socket, name_error: nil, name_taken: %{name: name, what: what})

      _ ->
        name(socket, name, term)
    end
  end

  def name_object(socket, _name), do: socket

  @doc "The object on the page takes the name that means another one."
  def replace_name(%{assigns: %{object: %{gone: false} = object, name_taken: %{}}} = socket),
    do: name(socket, socket.assigns.name_taken.name, object.term)

  def replace_name(socket), do: socket

  defp name(%{assigns: %{session_pid: nil}} = socket, _name, _term),
    do: assign(socket, :name_error, "The connection was lost, so it has no name yet.")

  defp name(%{assigns: %{session_pid: pid}} = socket, name, term) do
    ctx = RequestContext.build(socket)
    socket = assign(socket, :name_taken, nil)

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
               row <- ProcessTree.child_rows(rows),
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
            object: %{actor: true, path: path, what: what} = shown,
            watched: term
          }
        } = socket
      )
      when asked != nil and term != nil do
    socket = assign(socket, :stopping, nil)

    case Facade.dispatch(:kill, %{term: term}, RequestContext.build(socket)) do
      :ok ->
        pid = term |> pid() |> Work.pid_text() |> bare()
        object = %{path: path, gone: true, what: what, pid: pid, family: shown[:family]}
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
    pause = pause(:object, socket.assigns.actors_took)
    Process.send_after(self(), :next_object, pause)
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
      _ -> socket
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
