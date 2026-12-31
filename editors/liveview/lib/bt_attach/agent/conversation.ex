# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Conversation do
  @moduledoc """
  The one conversation with the agent (ADR 0169 Decision 2, BT-7277).

  It belongs to the front and not to a browser tab: closing a tab does not stop the
  agent, and every tab shows the same conversation. Stopping the front ends the agent.
  With a directory for it (the option `:kept`), the conversation is written down at the
  start and the end of each turn (`BtAttach.Agent.Kept`), so that it can be opened again.

  `snapshot/0` is all there is to show, `subscribe/0` sends `{:agent, snapshot}`
  whenever that changes. A snapshot is a map:

    * `:status`: `:idle`, `:running` or `:stopping`;
    * `:mode`: `:ask` or `:auto` (`BtAttach.Agent.Permission`); a new conversation
      starts in `:ask`;
    * `:choice`: the model and the effort for the next question (`BtAttach.Agent.Choice`),
      and `:default` what *Default* stands for in it;
    * `:answered`: the last model that answered with this choice, as Claude Code reports it,
      or nil;
    * `:used`: the person's own MCP servers that the agent has used in this conversation.
      From the first on, it asks in `:auto`, too, as others' texts can mislead it. Only
      what reads still runs without a question, such a server's reading tools included;
    * `:questions`: what the agent waits for, oldest first: `%{id, tool, label, what,
      kind, input}`. `kind` is `:code` if allowing the kind allows all code, else the
      tool, and `input` is all of what the tool would get;
    * `:waiting`: the messages written while the agent worked, oldest first: `%{id, text,
      held, given, pictures}`, with the number of the pictures. One that is `given` goes to
      the turn that runs, and the agent reads it at its next step. It is then an entry, and
      waits no more. Any other is sent when the turn before it has ended well. One that is
      `held` waits for the person: the turn was stopped or failed after it was written;
    * `:steers`: whether a message can go to the turn that runs. Not if Claude Code has said
      that it takes none, nor after the person has chosen another model or effort, or switched
      the guide, which counts from the next turn on;
    * `:guide`: the project's own text for agents, as it was at the last look, or nil
      (`BtAttach.Agent.Guide`). It goes along with the first question, and again when it has
      changed;
    * `:todo`: the agent's to-do list, as it reports it (`BtAttach.Agent.Todo`). Empty
      once the turn is over and all is done;
    * `:memory`: how full its memory is, `%{used, room}` in tokens, or nil while that isn't
      known (`BtAttach.Agent.Memory`), and `:summing` whether it makes room right now;
    * `:began`: where this conversation stands among other things of this node, as `:at` below
      has it, if the person began it with *New conversation*, else nil;
    * `:again`: whether `ask_again/1` can ask the last question again: the turn has failed;
    * `:entries`, oldest first: `%{id, at, kind, ...}` with kind `:question` (`:text`, and
      `:pictures`, how many went with it, and `:guide` if something was sent along about the
      guide: its name, with `:guide_gone` once it no longer applies), `:text`, `:error` or
      `:note` (`:text`), `:changed`, or
      `:step` (`:label`, `:what`, `:state`, `:result`, and `:code` if it evaluates some).
      `:at` orders them among other things of this node:
      `System.unique_integer([:positive, :monotonic])`.
      A question has a `:turn`: the id under which the workspace records what is changed for
      it. When it is answered, or was stopped, a `:changed` with the same `:turn` stands at
      its end, with `:began` and `:ended` in milliseconds since 1970. A question of an older
      IDE has none.
  """

  use GenServer

  alias BtAttach.Agent.{
    Choice,
    Claude,
    ClosedFiles,
    Guide,
    Kept,
    Lent,
    Memory,
    Operation,
    Permission,
    Picture,
    Quoted,
    Servers,
    Todo,
    Worker
  }

  alias BtAttach.IdeConfig

  require Logger

  @topic "agent:conversation"
  # The oldest entries go first. Claude Code keeps the whole session itself.
  @max_entries 500
  @max_prompt 100_000
  @max_waiting 10

  defstruct status: :idle,
            entries: [],
            next: 1,
            # When the person began it (`:began` in the moduledoc).
            began: nil,
            # The question of the last turn, `{text, pictures}`, until it is answered, and
            # whether that turn failed.
            last: nil,
            failed?: false,
            session: nil,
            # The file it is kept in, and its first words. Nothing is kept before a question.
            kept: nil,
            title: nil,
            # What this front has last read or written there (`Kept`).
            version: nil,
            worker: nil,
            # Whether that program takes messages during a turn, or nil while it isn't known.
            steers?: nil,
            mode: :ask,
            questions: [],
            waiting: [],
            # The processes that the names of the lent objects belong to (`Lent`), one for each
            # question that has any, with their number, the newest first.
            lent: [],
            todo: %Todo{},
            memory: %Memory{},
            # The kinds the person allowed for the rest of this turn.
            allowed: MapSet.new(),
            # The person's own MCP servers that Claude Code has, what it says of each, and
            # those that the agent has used in this conversation.
            servers: nil,
            states: %{},
            # The states of the program that runs now.
            reached: %{},
            used: [],
            # Those of `ide.toml`'s `mcp_trusted`, as it was read last.
            trusted: [],
            # The longest turn and the closed files that the worker was started with.
            rules: nil,
            # The person's servers as they are now, if they were looked at since the turn began.
            wanted: nil,
            # Whether the mode is somebody's choice, or a question was asked in it. Until then it
            # is the one of `ide.toml`.
            settled?: false,
            # The notes about them that are shown once in a conversation.
            told: MapSet.new(),
            choice: Choice.none(),
            default: Choice.none(),
            answered: nil,
            # What the worker was started with, and the last choice of a model that answered.
            given: nil,
            asked: Choice.none(),
            worked: nil,
            refused?: false,
            # Whether no part of the turn has failed.
            whole?: true,
            # The question that is being answered: `%{id, began}`.
            turn: nil,
            # The guide as it is now, and the version that the agent has: nil for none,
            # `:unknown` in an opened conversation, or `:withdrawn` once it was told that it
            # no longer applies. A turn that failed or was stopped leaves that uncertain.
            guide: nil,
            has_guide: nil,
            # What it was told that is, and what the person switched it to here if that could
            # not be remembered. And whether the last look at it failed.
            guide_name: nil,
            guide_on: nil,
            # Whether it was on when the turn began.
            guided?: nil,
            guide_unsure?: false,
            sure?: true,
            opts: []

  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  # For how long Claude Code may take to give a message back.
  @back_ms 3_000
  # Objects are lent within the call, and for each message that waits. Who gives up earlier
  # sends again what was taken.
  @patience_ms 20_000

  @doc """
  Ask a question, with pictures or without. While the agent works, it goes to the turn that
  runs (`:now`), and the agent reads it at its next step; or, with `:after`, it waits for the
  end of that turn. The second also holds for a command of Claude Code (`/…`), and where
  `:steers` in the snapshot is `false`.

  It is never an answer to an open permission question, whatever it says.

  It belongs to the turn that it was given to, and so does all that the agent does then: what
  was allowed for the turn stays allowed.

  `:brings_in` means that it would bring in a text of one of the person's servers with
  nobody asked (`BtAttach.Agent.Servers.brings_in?/2`).

  `objects` are live objects that the text names (`BtAttach.Agent.Lent`). They are lent to
  the agent when the message is sent, until this conversation ends. If that fails, nothing
  is sent, and `{:not_lent, sentence}` says why.
  """
  @spec ask(GenServer.server(), String.t(), [Picture.t()], [Lent.t()], :now | :after) ::
          :ok
          | {:error,
             :empty
             | :too_long
             | :too_many
             | :too_many_pictures
             | :brings_in
             | {:not_lent, String.t()}}
  def ask(server \\ __MODULE__, prompt, pictures \\ [], objects \\ [], at \\ :now)
      when is_binary(prompt) and is_list(pictures) and is_list(objects) and at in [:now, :after],
      do: GenServer.call(server, {:ask, String.trim(prompt), pictures, objects, at}, @patience_ms)

  @doc """
  Ask the question of the last turn again, which has failed (`:again` in the snapshot). What it
  named is lent already.
  """
  @spec ask_again(GenServer.server()) :: :ok | {:error, :gone | :brings_in}
  def ask_again(server \\ __MODULE__), do: GenServer.call(server, :ask_again, @patience_ms)

  @doc """
  Take a waiting message back. The reply has its text, its pictures and its objects.

  Claude Code is asked for one that was given to it. `:read` means that the agent was faster,
  and `:slow` that there is no answer yet. If it comes back after that, it is held, and so
  it is if `page`, the process that shows the reply, has ended in the meantime.
  """
  @spec take_back(GenServer.server(), pos_integer(), pid()) ::
          {:ok, String.t(), [Picture.t()], [Lent.t()]} | {:error, :gone | :read | :slow}
  def take_back(server \\ __MODULE__, id, page \\ self()) when is_pid(page),
    do: GenServer.call(server, {:take_back, id, page}, @patience_ms)

  @doc "Send a message that waits: at once if that is possible, else after the turn that runs."
  @spec release(GenServer.server(), pos_integer()) :: :ok | {:error, :gone | :brings_in}
  def release(server \\ __MODULE__, id), do: GenServer.call(server, {:release, id}, @patience_ms)

  @doc """
  Stop the agent and what it evaluates in the workspace. What waits is held, and not sent.
  """
  @spec stop(GenServer.server()) :: :ok
  def stop(server \\ __MODULE__), do: GenServer.call(server, :stop, @patience_ms)

  @doc """
  Answer an open question: allow this one call, or everything of its kind for the rest
  of the turn, or say no, with a sentence for the agent or without.
  """
  @spec answer(GenServer.server(), String.t(), :once | :kind | {:no, String.t() | nil}) ::
          :ok | {:error, :gone}
  def answer(server \\ __MODULE__, id, answer), do: GenServer.call(server, {:answer, id, answer})

  @doc """
  Change the mode, also in the middle of a turn. It counts from the next call on: what is
  being asked stays open until somebody answers it, as the switch stands beside it and is
  no answer.
  """
  @spec set_mode(GenServer.server(), Permission.mode()) :: :ok
  def set_mode(server \\ __MODULE__, mode) when mode in [:ask, :auto],
    do: GenServer.call(server, {:set_mode, mode})

  @doc "The person has changed `ide.toml`. It is read before each question anyway; now it shows at once."
  @spec look_at_settings(GenServer.server()) :: :ok
  def look_at_settings(server \\ __MODULE__), do: GenServer.cast(server, :look_at_settings)

  @doc """
  Choose the model and the effort from the next question on, also while the agent works.
  The conversation goes on with it. What `change` doesn't name stays as it is.
  """
  @spec choose(GenServer.server(), %{
          optional(:model) => String.t() | nil,
          optional(:effort) => String.t() | nil
        }) :: :ok | {:error, :not_offered}
  def choose(server \\ __MODULE__, change), do: GenServer.call(server, {:choose, change})

  @doc """
  Show that what was changed for the question `turn` was undone, in the conversation it is of,
  and tell the agent there with the next question. `told` is that text, or nil if it needs to
  know nothing.
  """
  @spec undone(GenServer.server(), String.t(), String.t(), String.t() | nil) :: :ok
  def undone(server \\ __MODULE__, turn, text, told),
    do: GenServer.call(server, {:undone, turn, text, told})

  @doc "The texts of the questions with these ids, also of other conversations."
  @spec questions(GenServer.server(), [String.t()]) :: %{String.t() => String.t()}
  def questions(server \\ __MODULE__, turns), do: GenServer.call(server, {:questions, turns})

  @doc "Look at the project's guide again. Whoever follows the conversation gets it."
  @spec look_at_guide(GenServer.server()) :: :ok
  def look_at_guide(server \\ __MODULE__), do: GenServer.call(server, :look_at_guide)

  @doc "Use the project's guide or not, from the next question on."
  @spec use_guide(GenServer.server(), boolean()) :: :ok | {:error, String.t()}
  def use_guide(server \\ __MODULE__, on?) when is_boolean(on?),
    do: GenServer.call(server, {:use_guide, on?})

  @doc "Forget the conversation; the next question starts another one."
  @spec clear(GenServer.server()) :: :ok | {:error, :busy}
  def clear(server \\ __MODULE__), do: GenServer.call(server, :clear)

  @doc "The conversations before this one, the latest first (`BtAttach.Agent.Kept`)."
  @spec older(GenServer.server()) :: [Kept.head()]
  def older(server \\ __MODULE__), do: GenServer.call(server, :older)

  @doc """
  Go on with an older conversation instead of this one, which is kept. Messages that wait for
  the person (`held`) come along, as they do with `clear/1`.
  """
  @spec open(GenServer.server(), String.t()) :: :ok | {:error, :busy | :gone}
  def open(server \\ __MODULE__, id), do: GenServer.call(server, {:open, id})

  @doc "Delete an older conversation. Claude Code's own record of it stays with Claude Code."
  @spec delete(GenServer.server(), String.t()) :: :ok | {:error, :not_deleted}
  def delete(server \\ __MODULE__, id), do: GenServer.call(server, {:delete, id})

  @spec snapshot(GenServer.server()) :: %{
          status: atom(),
          mode: Permission.mode(),
          choice: Choice.t(),
          default: Choice.t(),
          answered: String.t() | nil,
          used: [String.t()],
          guide: Guide.t() | nil,
          servers: [%{name: String.t(), address: String.t(), state: String.t()}],
          questions: [map()],
          waiting: [
            %{
              id: pos_integer(),
              text: String.t(),
              held: boolean(),
              given: boolean(),
              pictures: non_neg_integer()
            }
          ],
          steers: boolean(),
          todo: [Todo.task()],
          memory: %{used: pos_integer(), room: pos_integer()} | nil,
          summing: boolean(),
          began: pos_integer() | nil,
          again: boolean(),
          entries: [map()]
        }
  def snapshot(server \\ __MODULE__), do: GenServer.call(server, :snapshot)

  @doc "Whether the agent is in the middle of a turn; `false` where there is no agent."
  @spec working?(GenServer.server()) :: boolean()
  def working?(server \\ __MODULE__) do
    GenServer.call(server, :working?, 1_000)
  catch
    :exit, _ -> false
  end

  def subscribe, do: Phoenix.PubSub.subscribe(BtAttach.PubSub, @topic)

  @impl true
  def init(opts) do
    # So that `terminate/2` runs when the front stops.
    Process.flag(:trap_exit, true)
    # After a crash, the pages that show the lost conversation show the new one.
    {:ok, publish(new(as_now(opts))), {:continue, :look_at_guide}}
  end

  # After a crash `opts` are those of the front's start, and the file can say something else since.
  defp as_now(opts) do
    case Keyword.get(opts, :settings, fn -> nil end).() do
      nil ->
        opts

      {:ok, settings} ->
        Keyword.merge(opts, Map.to_list(settings))

      {:error, _why} ->
        last = Keyword.get(opts, :last, fn -> nil end).() || %{start: :confirm}
        Keyword.merge(opts, Map.to_list(last))
    end
  end

  # Not in `init/1`, which the start of the front waits for.
  @impl true
  def handle_continue(:look_at_guide, state), do: {:noreply, look_at(state)}

  @impl true
  def handle_call(:snapshot, _from, state), do: {:reply, view(state), state}

  def handle_call(:working?, _from, state), do: {:reply, state.status != :idle, state}

  def handle_call({:ask, "", [], _objects, _at}, _from, state),
    do: {:reply, {:error, :empty}, state}

  def handle_call({:ask, prompt, _, _, _}, _from, state) when byte_size(prompt) > @max_prompt,
    do: {:reply, {:error, :too_long}, state}

  def handle_call({:ask, prompt, pictures, objects, at}, _from, state) do
    servers = configured(state)

    cond do
      length(pictures) > Picture.max_count() ->
        {:reply, {:error, :too_many_pictures}, state}

      Servers.brings_in?(servers, prompt) ->
        {:reply, {:error, :brings_in}, state}

      state.status == :idle ->
        case lend(state, %{objects: objects, lent: nil}) do
          {:ok, state, _owner} -> {:reply, :ok, publish(begin(state, prompt, pictures, servers))}
          {:error, sentence} -> {:reply, {:error, {:not_lent, sentence}}, state}
        end

      length(state.waiting) >= @max_waiting ->
        {:reply, {:error, :too_many}, state}

      true ->
        # What was changed since the turn began can't reach it any more: then it waits.
        state = renewed(%{state | wanted: servers})
        # `now` is what the person wants, `sent` what became of it: `:giving` until the worker
        # has said how Claude Code calls it, then that key. `back` is who wants it back, and
        # `lent` the owner of the names of its objects, once it was given. `again`: the person
        # sent it once more while the agent was being stopped.
        message = %{id: state.next, text: prompt, pictures: pictures, objects: objects}
        message = Map.merge(message, %{held: false, now: at == :now, sent: nil})
        message = Map.merge(message, %{back: nil, lent: nil, again: false})
        # The agent gets them in the order they were written: this one after those that wait for
        # the same turn. Their objects are not lent while the page waits, because it would take
        # its message for lost when that takes long.
        behind? = Enum.any?(state.waiting, &to_give?(state, &1))
        if behind?, do: send(self(), :give_waiting)
        state = %{state | waiting: state.waiting ++ [message], next: state.next + 1}

        case if(behind?, do: {:ok, state}, else: give(state, message)) do
          {:ok, state} -> {:reply, :ok, publish(state)}
          {:error, sentence} -> {:reply, {:error, {:not_lent, sentence}}, without(state, message)}
        end
    end
  end

  def handle_call(:ask_again, _from, state) do
    servers = configured(state)

    # Another page may have been faster.
    case again?(state) && state.last do
      false ->
        {:reply, {:error, :gone}, state}

      {prompt, pictures} ->
        # The person may have named another server since.
        if Servers.brings_in?(servers, prompt),
          do: {:reply, {:error, :brings_in}, state},
          else: {:reply, :ok, publish(begin(state, prompt, pictures, servers))}
    end
  end

  def handle_call({:take_back, id, page}, from, state) do
    case Enum.find(state.waiting, &(&1.id == id)) do
      nil ->
        {:reply, {:error, :gone}, state}

      # Another page was faster.
      %{back: {_, _, _}} ->
        {:reply, {:error, :gone}, state}

      # While the agent is being stopped, it is not known yet if it has read it.
      %{sent: sent} = message when sent != nil ->
        if sent != :giving and state.status == :running, do: ask_back(state, sent)
        back = {from, page, Process.send_after(self(), {:slow, id}, @back_ms)}
        # It counts what the person wanted last.
        {:noreply, change(state, message, %{back: back, again: false})}

      message ->
        {:reply, itself(message), publish(not_lent(without(state, message), message))}
    end
  end

  def handle_call({:release, id}, _from, state) do
    message = Enum.find(state.waiting, &(&1.id == id))

    cond do
      message == nil ->
        {:reply, {:error, :gone}, state}

      Servers.brings_in?(configured(state), message.text) ->
        {:reply, {:error, :brings_in}, state}

      true ->
        again = message.sent != nil and state.status == :stopping
        state = change(state, message, %{held: false, now: true, again: again})
        state = if state.status == :idle, do: next(state), else: give_waiting(state)
        {:reply, :ok, publish(state)}
    end
  end

  def handle_call(:stop, _from, %{status: :running, worker: {_pid, _ref, guard}} = state) do
    Worker.stop(guard)
    {:reply, :ok, publish(hold(%{state | status: :stopping, questions: []}))}
  end

  def handle_call(:stop, _from, state), do: {:reply, :ok, state}

  def handle_call(:clear, _from, %{status: :idle} = state) do
    end_worker(state.worker)
    state = another(renewed(state))
    {:reply, :ok, publish(%{state | began: System.unique_integer([:positive, :monotonic])})}
  end

  def handle_call(:clear, _from, state), do: {:reply, {:error, :busy}, state}

  def handle_call(:older, _from, state),
    do: {:reply, Enum.reject(Kept.list(dir(state)), &(&1.id == state.kept)), state}

  def handle_call({:open, _id}, _from, %{status: status} = state) when status != :idle,
    do: {:reply, {:error, :busy}, state}

  def handle_call({:open, id}, _from, %{kept: id} = state), do: {:reply, :ok, state}

  def handle_call({:open, id}, _from, state) do
    case Kept.load(dir(state), id) do
      {:ok, head, entries} ->
        end_worker(state.worker)
        # Not with the mode for a new one: nobody chose Auto for this.
        state = %{with_trust(another(state)) | mode: :ask, settled?: true}
        state = %{state | kept: id, version: head.version, title: head.title}
        state = %{state | session: head.session, used: Kept.used_by(head)} |> marked()
        state = with_guide(state, head)
        state = Enum.reduce(entries, state, &add(&2, &1))
        noted = notes(state)
        # They are taken, so they are written down at once: maybe no question follows.
        {:reply, :ok, publish(if(noted == state, do: state, else: keep(noted)))}

      :error ->
        {:reply, {:error, :gone}, state}
    end
  end

  # The one that is open would be written again.
  def handle_call({:delete, id}, _from, %{kept: id} = state),
    do: {:reply, {:error, :not_deleted}, state}

  def handle_call({:delete, id}, _from, state) do
    case Kept.delete(dir(state), id) do
      :ok -> {:reply, :ok, state}
      {:error, _reason} -> {:reply, {:error, :not_deleted}, state}
    end
  end

  # From the worker, which waits for the reply.
  def handle_call({:may, pid, request, reading}, _from, %{worker: {pid, _, _}} = state)
      when state.status == :running do
    # What others wrote can mislead the agent, so from then on Auto asks, too. The trust is
    # looked up for each call: whoever takes it away means the next one, too.
    state = state |> with_trust() |> marked() |> tell_why()
    mode = if state.mode == :auto and wary(state) != [], do: :wary, else: state.mode
    names = Servers.names(state.servers)
    state = reached(state, request)

    # What others wrote may be behind a change, so then a person looks at it.
    may = IdeConfig.agent_rights()
    may = if wary(state) == [], do: may, else: Map.reject(may, &(elem(&1, 1) == :allow))

    request = Operation.judge(request, turns(state))

    case Permission.decide(request, mode, state.allowed, reading, names, may) do
      {:ask, kind} ->
        question =
          request["tool_name"]
          |> Claude.step(request["tool_input"])
          |> Map.merge(%{
            id: request["request_id"],
            kind: kind,
            file: request[:file],
            operation: with({:ok, operation} <- request[:operation], do: operation),
            cases: request[:cases] || [],
            input: request["tool_input"]
          })

        {:reply, :wait, publish(%{state | questions: state.questions ++ [question]})}

      :allow ->
        # Reading is a use of its server, too.
        used = use_server(state, %{kind: request["tool_name"]})
        {:reply, :allow, if(used == state, do: state, else: publish(used))}

      answer ->
        {:reply, answer, state}
    end
  end

  def handle_call({:may, _pid, _request, _reading}, _from, state),
    do: {:reply, {:deny, "The agent was stopped."}, state}

  # From a worker that nobody asked anything for a while. If a question went to it in the
  # meantime, it has to stay.
  def handle_call({:retire, pid}, _from, %{status: :idle, worker: {pid, ref, _}} = state) do
    Process.demonitor(ref, [:flush])
    {:reply, :ok, %{state | worker: nil}}
  end

  def handle_call({:retire, _pid}, _from, state), do: {:reply, :busy, state}

  def handle_call({:answer, id, answer}, _from, state) do
    question = Enum.find(state.questions, &(&1.id == id))
    once? = answer == :kind and question != nil and Permission.once?(question.kind)

    case {question, if(once?, do: :once, else: answer)} do
      {nil, _} ->
        {:reply, {:error, :gone}, state}

      {question, :kind} ->
        state = use_server(state, question)
        state = %{state | allowed: MapSet.put(state.allowed, question.kind)}
        {:reply, :ok, publish(settle(state, &(&1.kind == question.kind), :allow))}

      {question, :once} ->
        state = use_server(state, question)
        {:reply, :ok, publish(settle(state, &(&1.id == id), :allow))}

      {_, {:no, sentence}} ->
        no = {:deny, Permission.refusal(sentence)}
        {:reply, :ok, publish(settle(state, &(&1.id == id), no))}
    end
  end

  def handle_call({:choose, change}, _from, state) do
    choice = Map.merge(state.choice, change)

    if Choice.offered?(choice) do
      send(self(), :give_waiting)
      {:reply, :ok, publish(choose_now(state, choice))}
    else
      {:reply, {:error, :not_offered}, state}
    end
  end

  def handle_call({:undone, turn, text, told}, _from, state) do
    note = %{kind: :note, text: text}
    note = if told, do: Map.put(note, :tell, told), else: note

    if asked(state, turn) do
      {:reply, :ok, state |> add(note) |> keep() |> publish()}
    else
      with %{^turn => %{id: id}} <- Kept.questions(dir(state), [turn]),
           do: Kept.leave_note(dir(state), id, note)

      {:reply, :ok, state}
    end
  end

  def handle_call({:questions, turns}, _from, state) do
    here = for turn <- turns, text = asked(state, turn), into: %{}, do: {turn, text}
    kept = Kept.questions(dir(state), turns -- Map.keys(here))
    {:reply, Map.merge(Map.new(kept, fn {turn, %{text: text}} -> {turn, text} end), here), state}
  end

  def handle_call(:look_at_guide, _from, state), do: {:reply, :ok, look_at(state)}

  def handle_call({:use_guide, on?}, _from, state) do
    remembered = Keyword.get(state.opts, :switch_guide, fn _on? -> :ok end).(on?)
    # What can't be remembered holds here. And it shows at once, whatever the look gives.
    guide = state.guide && %{state.guide | on: on?}
    state = %{state | guide: guide, guide_on: if(remembered != :ok, do: on?)}
    send(self(), :give_waiting)
    {:reply, remembered, publish(seen(state))}
  end

  def handle_call({:set_mode, mode}, _from, %{mode: mode, settled?: true} = state),
    do: {:reply, :ok, state}

  def handle_call({:set_mode, :ask}, _from, state),
    do: {:reply, :ok, publish(%{state | mode: :ask, settled?: true})}

  def handle_call({:set_mode, :auto}, _from, state) do
    state = %{marked(with_trust(state)) | mode: :auto, settled?: true}

    if wary(state) == [] do
      own =
        case Servers.names(configured(state)) do
          [] -> ""
          names -> " Only tools of #{Enum.join(names, " and ")} that can write still ask."
        end

      open = if state.questions == [], do: "", else: " What it asks now still needs your answer."
      text = "Auto: the agent can now run any command as you, and nobody asks you first."
      {:reply, :ok, publish(add(state, %{kind: :note, text: text <> own <> open}))}
    else
      {:reply, :ok, publish(tell_why(state))}
    end
  end

  @impl true
  def handle_cast(:look_at_settings, state) do
    # Only during a turn: the next question reads them anyway.
    wanted = if state.status != :idle, do: configured(state)
    {:noreply, publish(renewed(%{state | wanted: wanted}))}
  end

  @impl true
  def handle_info({:agent_steers, pid, steers?}, %{worker: {pid, _, _}} = state),
    do: {:noreply, publish(give_waiting(%{state | steers?: steers?}))}

  # A choice may be again what the turn has. Whoever chose doesn't wait for the lending.
  def handle_info(:give_waiting, state), do: {:noreply, publish(give_waiting(state))}

  # A part of the turn failed, and the agent went on with a message. As when all of it fails,
  # it is not certain that the agent has what went along with the question.
  def handle_info({:agent_failed_before, pid, sentence}, %{worker: {pid, _, _}} = state) do
    state = %{state | sure?: false, whole?: false}
    {:noreply, publish(add(state, %{kind: :error, text: sentence}))}
  end

  def handle_info({:agent_given, pid, id, key}, %{worker: {pid, _, _}} = state) do
    case Enum.find(state.waiting, &(&1.id == id and &1.sent == :giving)) do
      nil ->
        {:noreply, state}

      message ->
        if message.back, do: ask_back(state, key)
        {:noreply, change(state, message, %{sent: key})}
    end
  end

  # The turn is over, or this program can't. So it goes after the turn.
  def handle_info({:agent_not_given, pid, id}, %{worker: {pid, _, _}} = state) do
    case Enum.find(state.waiting, &(&1.id == id and &1.sent == :giving)) do
      nil -> {:noreply, state}
      message -> {:noreply, publish(returned(state, message, message.held))}
    end
  end

  def handle_info(
        {:agent_message, pid, %{"type" => type, "message_id" => key}},
        %{worker: {pid, _, _}} = state
      )
      when type in ["message_read", "message_taken_back"] do
    case {type, Enum.find(state.waiting, &(&1.sent == key))} do
      {_, nil} ->
        {:noreply, state}

      # Here it stands in the conversation, where the agent has read it.
      {"message_read", message} ->
        reply_back(message, {:error, :read})
        question = %{kind: :question, text: message.text, pictures: length(message.pictures)}
        {:noreply, state |> without(message) |> add(question) |> keep() |> publish()}

      # With nobody waiting for it any more, it must not be lost, nor go by itself.
      {_, message} ->
        {:noreply, publish(returned(state, message, true))}
    end
  end

  def handle_info({:slow, id}, state) do
    case Enum.find(state.waiting, &(&1.id == id and &1.back != nil)) do
      nil ->
        {:noreply, state}

      message ->
        reply_back(message, {:error, :slow})
        {:noreply, change(state, message, %{back: nil})}
    end
  end

  def handle_info({:agent_message, pid, message}, %{worker: {pid, _, _}} = state) do
    before = state
    state = if id = message["session_id"], do: in_session(state, id), else: state
    state = if model = Claude.answered_by(message), do: answered(state, model), else: state
    state = if states = Claude.states(message), do: connected(state, states), else: state
    state = %{state | todo: Todo.take(state.todo, message)}
    state = %{state | memory: Memory.take(state.memory, message)}
    state = if Memory.summed_up?(message), do: summed_up(state), else: state
    state = message |> Claude.entries() |> Enum.reduce(state, &take/2)
    {:noreply, if(view(state) == view(before), do: state, else: publish(state))}
  end

  def handle_info({:agent_withdrew, pid, id}, %{worker: {pid, _, _}} = state),
    do: {:noreply, publish(%{state | questions: Enum.reject(state.questions, &(&1.id == id))})}

  def handle_info({:agent_forgot, pid}, %{worker: {pid, _, _}} = state),
    do:
      {:noreply,
       publish(%{state | session: nil, has_guide: nil, todo: %Todo{}, memory: %Memory{}})}

  def handle_info({:agent_refused_model, pid}, %{worker: {pid, _, _}} = state),
    do: {:noreply, %{state | refused?: true}}

  def handle_info({:agent_turn, pid, how}, %{worker: {pid, _, _}, status: :running} = state) do
    state = finish_steps(%{state | status: :idle})

    state =
      case how do
        :ok -> %{state | last: nil} |> told() |> over() |> next()
        {:error, sentence} -> state |> failed(sentence) |> over()
      end

    {:noreply, publish(keep(state))}
  end

  def handle_info({:agent_ended, pid, sentence}, %{worker: {pid, ref, _}, status: :running} = s) do
    Process.demonitor(ref, [:flush])
    state = over(failed(finish_steps(%{s | worker: nil, status: :idle}), sentence))
    {:noreply, publish(keep(state))}
  end

  def handle_info({:DOWN, ref, :process, _pid, reason}, %{worker: {_, ref, _}} = state) do
    status = state.status
    state = finish_steps(%{state | worker: nil, status: :idle})

    state =
      case status do
        :idle ->
          state

        :stopping ->
          state = %{state | sure?: false}
          text = "Stopped. What the agent changed until then is under Changes."
          # What was written after the stop is meant to be sent.
          state |> add(%{kind: :note, text: text}) |> over() |> next()

        :running ->
          Logger.error("The agent's process ended: #{inspect(reason)}")

          state |> failed("The agent ended unexpectedly. Ask again to start it anew.") |> over()
      end

    {:noreply, publish(if(status == :idle, do: state, else: keep(state)))}
  end

  def handle_info(_message, state), do: {:noreply, state}

  @impl true
  def terminate(_reason, state) do
    if state.status != :idle, do: keep(state)
    end_worker(state.worker)
  end

  # Another conversation, with what the person chose and wrote.
  defp another(state) do
    for {owner, _count} <- state.lent, do: Lent.give_back(owner)
    kept = Map.take(state, [:next, :choice, :worked, :guide, :guide_on])
    kept = Map.put(kept, :waiting, Enum.map(state.waiting, &%{&1 | lent: nil}))
    struct!(new(state.opts), kept)
  end

  defp new(opts) do
    %__MODULE__{
      opts: opts,
      mode: mode(Map.new(opts)),
      default: Keyword.get(opts, :default, Choice.none()),
      servers: Servers.none(),
      choice: Choice.read(opts[:choice_file])
    }
  end

  # Written down at once: without it nobody can go on, whatever ends the front.
  defp in_session(%{session: id} = state, id), do: state
  defp in_session(state, id), do: keep(%{marked(state) | session: id})

  defp dir(state), do: Keyword.get(state.opts, :kept, fn -> nil end).()

  defp keep(%{kept: nil} = state), do: state

  defp keep(state) do
    state = state |> apart() |> marked()
    :ok = Kept.mark(dir(state), state.session, state.used)
    version = Kept.new_id()

    head = %{
      id: state.kept,
      at: System.os_time(:second),
      title: state.title,
      session: state.session,
      used: state.used,
      version: version,
      # Not only with the question it went with: of a long conversation the first ones go.
      guide: state.has_guide && state.guide_name,
      guide_gone: state.has_guide == :withdrawn
    }

    entries = state.entries |> Enum.reverse() |> Enum.map(&Map.drop(&1, [:id, :at]))

    case Kept.store(dir(state), head, entries) do
      :ok -> %{state | version: version}
      {:error, :not_kept} -> state
    end
  end

  # Another front of the person has gone on with this conversation. Neither may overwrite the
  # other, so from here on it is one of its own.
  defp apart(%{version: version} = state) do
    case Kept.look(dir(state), state.kept) do
      {:ok, head} when head.version != version -> %{state | kept: Kept.new_id()}
      _ -> state
    end
  end

  # Another front can go on with the same session of Claude Code, now or later. The texts of
  # a server that is used there are then in what the agent remembers here, too.
  defp marked(state) do
    case Kept.used_in(dir(state), state.session) -- state.used do
      [] ->
        state

      new ->
        tell_why(%{state | used: state.used ++ new, allowed: MapSet.new()})
    end
  end

  # A conversation that began in Auto: nobody switched to it, so nothing was said yet.
  defp say_auto(%{mode: :auto, settled?: false} = state) do
    text =
      "Auto, as your settings say: the agent can run any command as you, and nobody asks you first."

    add(state, %{kind: :note, text: text})
  end

  defp say_auto(state), do: state

  # Start a turn. The pictures go with it, and only their number stays here.
  defp begin(state, prompt, pictures, servers) do
    state = state |> notes() |> renewed() |> say_auto()
    state = %{state | settled?: true, wanted: nil}
    had = state.has_guide
    {state, sent, about} = guided(state, prompt)
    sent = sent <> undone_since(state, prompt)
    turn = %{id: Kept.new_id(), began: System.os_time(:millisecond)}
    state = %{state | turn: turn, last: {prompt, pictures}, failed?: false}
    question = %{kind: :question, text: prompt, pictures: length(pictures)}
    question = Map.merge(question, %{turn: turn.id, began: turn.began})
    state = add(state, Map.merge(question, about))

    # In a conversation that goes on: else the mark at the question says enough.
    state =
      if is_binary(had) and is_binary(state.has_guide) and had != state.has_guide,
        do: add(state, %{kind: :note, text: "The agent has #{about.guide} as it is now."}),
        else: state

    sent = Servers.bring_in_nothing(servers, sent) <> prompt

    title =
      if pictures != [] and Kept.asked(prompt) == "", do: "A picture", else: Kept.title(prompt)

    state = %{state | kept: state.kept || Kept.new_id(), title: state.title || title}
    given = Choice.given(state.choice, state.default)
    same_model? = state.choice.model == state.asked.model
    state = if same_model?, do: state, else: %{state | memory: Memory.other_model(state.memory)}

    # A running Claude Code keeps its model and its servers, and one that isn't signed in
    # to a server, or didn't reach it, may stay so. Another one resumes the same conversation.
    same? =
      given == state.given and rules(state) == state.rules and
        Servers.same?(servers, state.servers) and
        not Enum.any?(Map.values(state.states), &(&1 in ["needs-auth", "failed"]))

    if not same?, do: end_worker(state.worker)

    worker =
      case if(same?, do: state.worker) do
        nil ->
          opts = [given: given] ++ with_servers(state.opts, servers)
          Worker.start({sent, pictures, turn.id}, state.session, opts)

        {pid, _ref, _guard} = worker ->
          Worker.ask(pid, {sent, pictures, turn.id})
          worker
      end

    state = %{
      state
      | status: :running,
        reached: if(worker == state.worker, do: state.reached, else: %{}),
        steers?: if(worker == state.worker, do: state.steers?),
        guided?: state.guide && state.guide.on,
        worker: worker,
        given: given,
        rules: rules(state),
        asked: state.choice,
        servers: servers,
        allowed: MapSet.new(),
        refused?: false,
        whole?: true
    }

    keep(
      Enum.reduce(servers.refused, state, fn {_name, why}, state -> tell_once(state, why, why) end)
    )
  end

  # The end of what was said and done for this question.
  defp over(%{turn: nil} = state), do: state

  defp over(%{turn: %{id: id, began: began}} = state) do
    changed = %{kind: :changed, turn: id, began: began, ended: System.os_time(:millisecond)}
    add(%{state | turn: nil}, changed)
  end

  # What was left for this conversation while it was not open here.
  defp notes(state),
    do: dir(state) |> Kept.take_notes(state.kept) |> Enum.reduce(state, &add(&2, &1))

  # The questions of this conversation, as the workspace knows them.
  defp turns(state), do: for(%{kind: :question, turn: turn} <- state.entries, do: turn)

  defp asked(state, turn),
    do: Enum.find_value(state.entries, &(&1.kind == :question and &1[:turn] == turn and &1.text))

  # A command of Claude Code has to come first. It goes with the next question.
  defp undone_since(_state, "/" <> _), do: ""

  defp undone_since(state, _prompt),
    do: Quoted.block(for %{tell: tell} <- Enum.reverse(state.entries), do: tell)

  # Only now it is certain that the agent has what went along. What was undone since the
  # question was sent goes with the next one. The question is the one that began the turn, not
  # one that reached the agent in the middle of it, which has no `:turn`.
  defp told(%{whole?: false} = state), do: state

  defp told(state) do
    question = Enum.find(state.entries, &(&1.kind == :question and &1[:turn] != nil))

    entries =
      for entry <- state.entries do
        if question != nil and entry.at < question.at and
             not String.starts_with?(question.text, "/"),
           do: Map.delete(entry, :tell),
           else: entry
      end

    %{state | entries: entries}
  end

  # What goes in front of this question about the project's guide, if anything has to.
  defp guided(state, prompt) do
    state = seen(state)
    guide = state.guide
    version = Guide.version(guide)

    cond do
      # The look failed, and what the agent has may still be right.
      state.guide_unsure? ->
        {state, "", %{}}

      # A command of Claude Code has to come first. The guide goes with the next question.
      String.starts_with?(prompt, "/") ->
        {state, "", %{}}

      version != nil and version == state.has_guide and state.sure? ->
        {state, "", %{}}

      version != nil ->
        state = %{state | has_guide: version, guide_name: guide.name, sure?: true}
        {state, Guide.told(guide), %{guide: guide.name}}

      state.has_guide not in [nil, :withdrawn] or
          (state.has_guide == :withdrawn and not state.sure?) ->
        gone = %{guide: state.guide_name, guide_gone: true}
        {%{state | has_guide: :withdrawn, sure?: true}, Guide.withdrawn(gone.guide), gone}

      true ->
        {state, "", %{}}
    end
  end

  defp seen(state) do
    case Keyword.get(state.opts, :guide, fn -> nil end).() do
      :unsure -> %{state | guide: chosen(state.guide, state), guide_unsure?: true}
      guide -> %{state | guide: chosen(guide, state), guide_unsure?: false}
    end
  end

  defp chosen(%{} = guide, %{guide_on: on?}) when is_boolean(on?), do: %{guide | on: on?}
  defp chosen(guide, _state), do: guide

  defp look_at(state) do
    now = seen(state)
    if now.guide == state.guide, do: now, else: publish(now)
  end

  # The agent of an opened conversation may have one, but which isn't known.
  defp with_guide(state, %{guide: nil}), do: state

  defp with_guide(state, %{guide: name, guide_gone: gone?}) do
    has = if gone?, do: :withdrawn, else: :unknown
    %{state | has_guide: has, guide_name: name, sure?: false}
  end

  # Read each time: a change counts from the next question on.
  defp configured(state), do: Keyword.get(state.opts, :servers, &Servers.none/0).()

  # The settings of `ide.toml` as they are now. With one that can't be meant, all stay as they were
  # but `start`.
  defp renewed(state) do
    case Keyword.get(state.opts, :settings, fn -> nil end).() do
      nil ->
        with_trust(state)

      {:ok, %{default: default} = settings} ->
        with_trust(%{
          state
          | mode: if(state.settled?, do: state.mode, else: mode(settings)),
            opts: Keyword.merge(state.opts, Map.to_list(settings)),
            default: default,
            told: MapSet.delete(state.told, :settings)
        })

      {:error, why} ->
        # What the file says now of Auto isn't known, so nothing begins in it.
        state = %{
          state
          | mode: if(state.settled?, do: state.mode, else: :ask),
            opts: Keyword.put(state.opts, :start, :confirm)
        }

        tell_once(
          with_trust(state),
          :settings,
          "Your settings stay as they were, but nothing new begins in Auto: #{why}"
        )
    end
  end

  defp mode(%{start: :auto}), do: :auto
  defp mode(_settings), do: :ask

  defp rules(state), do: Keyword.take(state.opts, [:turn_ms, :closed])

  defp with_servers(opts, servers), do: Keyword.put(opts, :servers, servers)

  # What Claude Code says about the person's servers, at its start and when it is asked.
  defp connected(state, states) do
    states = Map.take(states, Servers.names(state.servers))
    changed = for {name, now} <- Enum.sort(states), state.states[name] != now, do: {name, now}
    state = %{state | states: states, reached: states}

    Enum.reduce(changed, state, fn {name, now}, state ->
      case now do
        "needs-auth" ->
          add(state, %{
            kind: :note,
            text:
              "You aren't signed in to #{name}, so the agent can't use it. Run " <>
                "`claude mcp login #{name}` in a terminal, then ask again."
          })

        "failed" ->
          add(state, %{
            kind: :note,
            text: "#{name} (#{state.servers.addresses[name]}) can't be reached now."
          })

        _ ->
          state
      end
    end)
  end

  # Set when a call is allowed, not when its answer comes: nothing can run in between. What
  # was allowed before was allowed without the texts of this server.
  defp use_server(state, question) do
    with {server, _tool} <- Servers.tool(question.kind),
         true <- server in Servers.names(state.servers),
         false <- server in state.used do
      # Kept before the call is allowed: opened again, the conversation still has the texts.
      tell_why(keep(%{state | used: state.used ++ [server], allowed: MapSet.new()}))
    else
      _ -> state
    end
  end

  # A server that was still connecting is there once one of its tools can be used. For one
  # without a sign-in a tool proves nothing: there may be one that offers to sign in.
  defp reached(state, request) do
    with {server, _tool} <- Servers.tool(request["tool_name"]),
         true <- state.reached[server] in [nil, "pending"] do
      %{state | reached: Map.put(state.reached, server, "connected")}
    else
      _ -> state
    end
  end

  defp tell_why(%{mode: :auto} = state) do
    case wary(state) do
      [] -> state
      [first | _] -> tell_once(state, :why, "#{first}'s texts can mislead, so Auto asks now.")
    end
  end

  defp tell_why(state), do: state

  # The person's servers whose texts are in the conversation, without those that they trust.
  defp wary(state), do: state.used -- state.trusted

  defp with_trust(state),
    do: %{state | trusted: Keyword.get(state.opts, :trusted, fn -> [] end).()}

  defp tell_once(state, key, text) do
    if key in state.told,
      do: state,
      else: add(%{state | told: MapSet.put(state.told, key)}, %{kind: :note, text: text})
  end

  # Send the first message that waits for the end of a turn, if there is one.
  defp next(state) do
    case Enum.find(state.waiting, &(not &1.held)) do
      nil ->
        state

      message ->
        servers = configured(state)

        # The person may have named another server since it was written.
        with false <- Servers.brings_in?(servers, message.text),
             {:ok, state, _owner} <- lend(state, message) do
          state
          |> without(message)
          |> begin(message.text, message.pictures, servers)
          |> give_waiting()
        else
          true -> not_sent(state, "it would bring in a server's text by itself.")
          {:error, sentence} -> not_sent(state, sentence)
        end
    end
  end

  defp not_sent(state, why) do
    state |> add(unsent(why)) |> hold()
  end

  # What was to reach the agent at once and came too late for the turn before. A workspace may
  # be slow to lend, so after one lending everybody else has a turn first, a stop above all.
  defp give_waiting(state) do
    case Enum.find(state.waiting, &to_give?(state, &1)) do
      nil ->
        state

      message ->
        state =
          case give(state, message) do
            {:ok, state} -> state
            # It alone is held, so that it doesn't keep back the others.
            {:error, why} -> state |> change(message, %{held: true}) |> add(unsent(why))
          end

        if message.objects == [] do
          give_waiting(state)
        else
          send(self(), :give_waiting)
          state
        end
    end
  end

  defp unsent(why), do: %{kind: :error, text: "A waiting message was not sent: #{why}"}

  # Hand a message to the turn that runs, if it is one for that and there is such a turn.
  defp give(state, message) do
    if to_give?(state, message) do
      with {:ok, state, owner} <- lend(state, message) do
        {pid, _ref, _guard} = state.worker
        Worker.give(pid, message.id, message.text, message.pictures)
        {:ok, change(state, message, %{sent: :giving, lent: owner})}
      end
    else
      {:ok, state}
    end
  end

  # What the program can is known once it runs. Until then the message is still here, so that
  # it can be taken back.
  defp to_give?(state, message),
    do: state.steers? == true and message.sent == nil and for_this_turn?(state, message)

  defp for_this_turn?(state, message) do
    state.status == :running and at_once?(state) and message.now and not message.held and
      not String.starts_with?(message.text, "/") and
      not Servers.brings_in?(state.servers, message.text)
  end

  # A choice counts from the next message on. The turn that runs can't have it any more, so a
  # message written after it waits for the next one.
  defp at_once?(state) do
    state.steers? != false and
      (state.status == :idle or
         (Choice.given(state.choice, state.default) == state.given and
            rules(state) == state.rules and
            (state.wanted == nil or Servers.same?(state.wanted, state.servers)) and
            (state.guide == nil or state.guided? in [nil, state.guide.on])))
  end

  defp ask_back(%{worker: {pid, _ref, _guard}}, key), do: Worker.take_back(pid, key)

  defp change(state, %{id: id}, change) do
    waiting = Enum.map(state.waiting, &if(&1.id == id, do: Map.merge(&1, change), else: &1))
    %{state | waiting: waiting}
  end

  defp without(state, %{id: id}),
    do: %{state | waiting: Enum.reject(state.waiting, &(&1.id == id))}

  defp itself(message), do: {:ok, message.text, message.pictures, message.objects}

  # A message that the agent has not read and won't: for who wanted it back, else it waits.
  defp returned(state, %{back: nil} = message, held?),
    do: change(state, message, %{sent: nil, held: held? and not message.again, again: false})

  defp returned(state, %{back: {_from, page, timer}} = message, _held?) do
    if Process.alive?(page) do
      reply_back(message, itself(message))
      state |> without(message) |> not_lent(message)
    else
      # Its page is gone, and the message would go with it.
      Process.cancel_timer(timer)
      change(state, message, %{sent: nil, held: true, back: nil, again: false})
    end
  end

  defp reply_back(%{back: nil}, _reply), do: :ok

  defp reply_back(%{back: {from, _page, timer}}, reply) do
    Process.cancel_timer(timer)
    GenServer.reply(from, reply)
  end

  # The names belong to this conversation, and go when another one takes its place.
  defp lend(state, %{objects: []}), do: {:ok, state, nil}

  defp lend(state, %{objects: objects, lent: before}) do
    # A message that was given and not read has its names already, and only their owner can
    # have them again.
    before = if List.keymember?(state.lent, before, 0), do: before
    owner = before || Lent.owner()

    case Keyword.get(state.opts, :lend, &Lent.lend/2).(owner, objects) do
      :ok ->
        lent = List.keydelete(state.lent, owner, 0)
        {:ok, %{state | lent: newest([{owner, length(objects)} | lent])}, owner}

      {:error, _} = error ->
        if before == nil, do: Lent.give_back(owner)
        error
    end
  end

  # The agent has not read the message, so it doesn't know the names either.
  defp not_lent(state, %{lent: nil}), do: state

  defp not_lent(state, %{lent: owner}) do
    Lent.give_back(owner)
    %{state | lent: List.keydelete(state.lent, owner, 0)}
  end

  # Those of the oldest questions go when there are too many.
  defp newest(lent) do
    {kept, _count} =
      Enum.flat_map_reduce(lent, 0, fn {owner, count} = one, before ->
        if before + count <= Lent.most() do
          {[one], before + count}
        else
          Lent.give_back(owner)
          {[], Lent.most()}
        end
      end)

    kept
  end

  # What waits was written for a turn that went on.
  defp hold(state), do: %{state | waiting: Enum.map(state.waiting, &%{&1 | held: true})}

  # The question may not have reached Claude Code, and what went along with it neither.
  defp failed(state, sentence),
    do:
      %{state | sure?: false, failed?: true}
      |> add(%{kind: :error, text: sentence})
      |> back()
      |> hold()

  # Not after a message that joined the turn: the agent may have been at that one.
  defp again?(%{status: :idle, failed?: true, last: {prompt, _pictures}} = state),
    do: match?(%{text: ^prompt}, Enum.find(state.entries, &(&1.kind == :question)))

  defp again?(_state), do: false

  defp choose_now(state, choice) do
    Choice.write(state.opts[:choice_file], choice)
    # Who answered belongs to the model that was chosen then.
    answered = if choice.model == state.asked.model, do: state.answered
    %{state | choice: choice, answered: answered}
  end

  defp summed_up(state) do
    text = "Claude Code summed the conversation up, to make room in the agent’s memory."
    # What it had of the project's guide may be gone with the rest.
    add(%{state | sure?: false}, %{kind: :note, text: text})
  end

  defp answered(state, model) do
    # The person may have chosen another one in the meantime.
    now = if state.choice.model == state.asked.model, do: model
    %{state | answered: now, worked: state.asked.model}
  end

  # After a model was refused, the one before it is chosen again.
  defp back(%{refused?: true, choice: %{model: model}, asked: %{model: model}} = state)
       when model != nil do
    # A refused one is never the last that answered, unless the account has changed.
    before = if state.worked != model, do: state.worked
    state = choose_now(state, %{state.choice | model: before})
    name = if before, do: String.capitalize(before), else: "Default"

    add(state, %{kind: :note, text: "The model is #{name} again. Your question was not answered."})
  end

  defp back(state), do: state

  # Wait for the guard: it is done when the agent's process group is gone.
  defp end_worker(nil), do: :ok

  defp end_worker({_pid, ref, guard}) do
    Process.demonitor(ref, [:flush])
    guard_ref = Process.monitor(guard)
    Worker.stop(guard)

    receive do
      {:DOWN, ^guard_ref, :process, _, _} -> :ok
    after
      4_000 -> :ok
    end
  end

  defp take({:text, text}, state), do: add(state, %{kind: :text, text: text})

  defp take({:step, id, step}, state),
    do: add(state, Map.merge(step, %{kind: :step, use: id, state: :running, result: ""}))

  defp take({:step_closed, id}, state) do
    closed = %{state: :refused, result: ClosedFiles.sentence()}
    update_steps(state, &(&1.use == id), &Map.merge(&1, closed))
  end

  defp take({:step_done, id, how, result}, state) do
    update_steps(state, &(&1.use == id), fn step ->
      cond do
        how == :failed and step.state == :refused ->
          step

        how != :failed ->
          %{step | state: how, result: result}

        Permission.refused?(result) ->
          %{step | state: :refused, result: result}

        # Claude Code refused it by our rules, and says so in words about settings.
        Claude.own_tool?(step.tool) and ClosedFiles.refused?(result) ->
          %{step | state: :refused, result: ClosedFiles.sentence()}

        true ->
          %{step | state: how, result: result}
      end
    end)
  end

  # A step whose end was not reported: the agent was stopped or failed in it. Its
  # question is gone, too, and a to-do list that is done, and it reads no message any more.
  defp finish_steps(state) do
    memory = %{state.memory | summing: false}

    # A message that Claude Code had without reading it can only be left when it has ended.
    # One that was still on its way there never arrived.
    state =
      for %{sent: sent} = message when sent != nil <- state.waiting, reduce: state do
        state -> returned(state, message, message.held or sent != :giving)
      end

    %{state | questions: [], todo: Todo.settle(state.todo), memory: memory}
    |> update_steps(&(&1.state == :running), &%{&1 | state: :stopped})
  end

  # Give `answer` to the open questions that `match?`. What was turned off in the settings
  # since then is not allowed any more.
  defp settle(state, match?, answer) do
    {settled, open} = Enum.split_with(state.questions, match?)
    may = if answer == :allow and settled != [], do: IdeConfig.agent_rights(), else: %{}

    for question <- settled do
      {pid, _, _} = state.worker
      Worker.answer(pid, question.id, Permission.turned_off(question, may) || answer)
    end

    %{state | questions: open}
  end

  defp update_steps(state, match?, change) do
    entries =
      Enum.map(state.entries, fn entry ->
        if entry.kind == :step and match?.(entry), do: change.(entry), else: entry
      end)

    %{state | entries: entries}
  end

  defp add(state, entry) do
    # As the runs of the person are numbered, to put both in one order (`Next.Stream`).
    at = System.unique_integer([:positive, :monotonic])

    entries =
      Enum.take([Map.merge(entry, %{id: state.next, at: at}) | state.entries], @max_entries)

    %{state | entries: entries, next: state.next + 1}
  end

  defp view(state) do
    %{
      status: state.status,
      mode: state.mode,
      choice: state.choice,
      default: state.default,
      answered: state.answered,
      used: wary(state),
      guide: state.guide,
      servers: servers(state),
      questions: state.questions,
      waiting:
        for one <- state.waiting do
          one
          |> Map.take([:id, :text, :held])
          |> Map.put(:given, on_its_way?(state, one))
          |> Map.put(:pictures, length(one.pictures))
        end,
      steers: at_once?(state),
      todo: state.todo.tasks,
      # Another model can hold more or less, and says so only with its first answer.
      memory: if(state.choice.model == state.asked.model, do: Memory.shown(state.memory)),
      summing: state.memory.summing,
      began: state.began,
      again: again?(state),
      entries: Enum.reverse(state.entries)
    }
  end

  # Also while the program starts, and it is not known yet if it can take one.
  defp on_its_way?(state, one) do
    not one.held and not one.again and
      (one.sent != nil or (state.steers? == nil and for_this_turn?(state, one)))
  end

  # The person's servers that the running program was started with.
  defp servers(state) do
    for {name, address} <- Enum.sort(state.servers.addresses),
        do: %{name: name, address: address, state: state.reached[name] || "pending"}
  end

  defp publish(state) do
    if Process.whereis(BtAttach.PubSub),
      do: Phoenix.PubSub.local_broadcast(BtAttach.PubSub, @topic, {:agent, view(state)})

    state
  end
end
