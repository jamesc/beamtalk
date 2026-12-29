# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Kept do
  @moduledoc """
  The conversations with the agent, on disk (ADR 0169 Decision 6, BT-7342).

  A file has what the panel showed, and the id of Claude Code's session. What the agent
  remembers is in Claude Code's own transcript, which has no documented form: it is
  needed to go on with a conversation, and is not read here.

  The files are in the directory of the workspace, as the drafts are (`BtAttach.Drafts`):
  outside the project, for their owner only, and gone when the workspace is deleted. The
  first line of a file is what the list shows, so the list doesn't read the rest.

  Which of the person's servers were used is also written down for each session of Claude
  Code (`mark/3`), as two conversations can share one: two fronts that went on with the same
  conversation. Those files are only added to, and stay when a conversation is deleted: they
  have the names of servers, and nothing of what was said.
  """

  alias BtAttach.AtomicFile
  alias BtAttach.BeamtalkHome

  require Logger

  @dir_name "ide-conversations"
  # Claude Code tidies up its own after 30 days, so an old one can only be read.
  @max_kept 50
  @max_title 120
  @max_head 10_000
  @some_server "a server"

  @fields %{
    question: [:text],
    text: [:text],
    error: [:text],
    note: [:text],
    changed: [:turn],
    step: [:tool, :label, :what, :use, :result]
  }
  @states %{"ok" => :ok, "failed" => :failed, "refused" => :refused}

  @typedoc """
  `used` are the person's own MCP servers that the agent has used in it, or `:unknown`, which
  counts as some (ADR 0169 Amendment 1). `version` is another one each time it is written, so
  that a front sees when another front on this workspace has written the file since.
  """
  @type head :: %{
          id: String.t(),
          at: integer(),
          title: String.t(),
          session: String.t() | nil,
          used: [String.t()] | :unknown,
          version: String.t() | nil,
          guide: String.t() | nil,
          guide_gone: boolean()
        }

  @doc "Where the conversations of this workspace are, or nil if it isn't on this machine."
  @spec dir() :: Path.t() | nil
  def dir do
    case BeamtalkHome.dir_of(BtAttach.Workspace.node_name()) do
      {:ok, _id, dir} -> Path.join(dir, @dir_name)
      :error -> nil
    end
  end

  @spec new_id() :: String.t()
  def new_id, do: Base.encode16(:crypto.strong_rand_bytes(8), case: :lower)

  @doc """
  What the person wrote. What was run and goes along stands before it, each line with a `>`.
  """
  @spec asked(String.t()) :: String.t()
  def asked(text) do
    text
    |> String.split("\n")
    |> Enum.drop_while(&(&1 == "" or String.starts_with?(&1, "> ")))
    |> Enum.join("\n")
  end

  # Not cut by letters: one can have any number of accents, and the head has to stay short.
  @doc "The first words of a conversation, on one line."
  @spec title(String.t()) :: String.t()
  def title(text) do
    asked = asked(text)

    if(asked == "", do: text, else: asked)
    |> String.slice(0, 2 * @max_title)
    |> String.split()
    |> Enum.join(" ")
    |> String.codepoints()
    |> Enum.take(@max_title)
    |> Enum.join()
  end

  @doc "All of them, the latest first."
  @spec list(Path.t() | nil) :: [head()]
  def list(nil), do: []

  def list(dir) do
    dir
    |> Path.join("*.json")
    |> Path.wildcard()
    |> Enum.flat_map(fn file ->
      case head(file) do
        {:ok, head} -> [head]
        :error -> []
      end
    end)
    |> Enum.sort_by(& &1.at, :desc)
  end

  @doc "Write one, and take away the oldest if there are too many."
  @spec store(Path.t() | nil, head(), [map()]) :: :ok | {:error, :not_kept}
  def store(nil, _head, _entries), do: :ok

  def store(dir, head, entries) do
    with {:ok, first} <- Jason.encode(head),
         {:ok, rest} <- Jason.encode(entries),
         :ok <- private(dir),
         :ok <- AtomicFile.write(file(dir, head.id), [first, "\n", rest], mode: 0o600) do
      dir |> list() |> Enum.drop(@max_kept) |> Enum.each(&delete(dir, &1.id))
    else
      # A reason that is no atom has the text in it, which has no place in the log.
      {:error, reason} ->
        reason = if is_atom(reason), do: reason, else: :not_text
        Logger.warning("The agent's conversation can't be kept in #{dir}: #{reason}")

        # What is there from before would say that a server was not used.
        with {:ok, %{used: used}} when used != head.used <- head(file(dir, head.id)),
             do: File.rm(file(dir, head.id))

        {:error, :not_kept}
    end
  end

  @doc "What the list shows of one of them, as it is now."
  @spec look(Path.t() | nil, String.t()) :: {:ok, head()} | :error
  def look(dir, id), do: if(dir != nil and id?(id), do: head(file(dir, id)), else: :error)

  @doc "One of them, with its entries, oldest first."
  @spec load(Path.t() | nil, String.t()) :: {:ok, head(), [map()]} | :error
  def load(dir, id) do
    with true <- dir != nil and id?(id),
         file = file(dir, id),
         {:ok, head} <- head(file),
         {:ok, text} <- File.read(file),
         [_, rest] <- String.split(text, "\n", parts: 2),
         {:ok, entries} when is_list(entries) <- Jason.decode(rest) do
      {:ok, head, entries |> Enum.flat_map(&entry/1) |> with_ends()}
    else
      _ -> :error
    end
  end

  # The IDE ended in the middle of these, or they are still being answered. A question without
  # an id belongs to the turn before it: it reached the agent while that ran.
  defp with_ends(entries) do
    ended = for %{kind: :changed, turn: turn} <- entries, into: MapSet.new(), do: turn

    entries
    |> Enum.chunk_while(
      [],
      fn
        %{kind: :question, turn: _} = entry, [] -> {:cont, [entry]}
        %{kind: :question, turn: _} = entry, before -> {:cont, Enum.reverse(before), [entry]}
        entry, before -> {:cont, [entry | before]}
      end,
      &{:cont, Enum.reverse(&1), []}
    )
    |> then(&Enum.zip(&1, Enum.drop(&1, 1) ++ [[]]))
    |> Enum.flat_map(fn
      {[%{kind: :question, turn: turn, began: began} | _] = said, next} ->
        # What was made after the next question began is not made for this one.
        until = with [%{began: until} | _] <- next, do: until, else: (_ -> nil)
        changed = %{kind: :changed, turn: turn, began: began, ended: until}
        if turn in ended, do: said, else: said ++ [changed]

      {said, _next} ->
        said
    end)
  end

  @doc """
  The questions with these ids (`turn`), of any kept conversation: the text, and the id of the
  conversation.
  """
  @spec questions(Path.t() | nil, [String.t()]) :: %{
          String.t() => %{id: String.t(), text: String.t()}
        }
  def questions(nil, _turns), do: %{}
  def questions(_dir, []), do: %{}

  def questions(dir, turns) do
    for file <- dir |> Path.join("*.json") |> Path.wildcard(),
        {:ok, text} <- [File.read(file)],
        Enum.any?(turns, &String.contains?(text, &1)),
        id = Path.basename(file, ".json"),
        {:ok, _head, entries} <- [load(dir, id)],
        %{kind: :question, turn: turn, text: asked} <- entries,
        turn in turns,
        into: %{},
        do: {turn, %{id: id, text: asked}}
  end

  @doc """
  Leave a note for a conversation that isn't open here. Whoever goes on with it gets it
  (`take_notes/2`): the file itself belongs to the front that has it open.
  """
  @spec leave_note(Path.t(), String.t(), map()) :: :ok | {:error, term()}
  def leave_note(dir, id, note) do
    file = notes(dir, id)

    with {:ok, line} <- Jason.encode(note),
         :ok <- File.write(file, [line, "\n"], [:append]),
         do: File.chmod(file, 0o600)
  end

  @doc "The notes that were left for it, which are then gone."
  @spec take_notes(Path.t() | nil, String.t() | nil) :: [map()]
  def take_notes(dir, id) when dir == nil or id == nil, do: []

  def take_notes(dir, id) do
    file = notes(dir, id)

    # Moved first: only one front gets them, and none that comes in between is lost.
    taken = file <> "." <> new_id()

    with :ok <- File.rename(file, taken),
         {:ok, text} <- File.read(taken) do
      File.rm(taken)

      for line <- String.split(text, "\n", trim: true),
          {:ok, given} <- [Jason.decode(line)],
          note <- entry(given),
          do: note
    else
      _ -> []
    end
  end

  defp notes(dir, id), do: Path.join(dir, id <> ".notes")

  @spec delete(Path.t() | nil, String.t()) :: :ok | {:error, File.posix()}
  def delete(dir, id) do
    if dir != nil and id?(id), do: File.rm(notes(dir, id))

    case (dir != nil and id?(id)) && File.rm(file(dir, id)) do
      {:error, reason} when reason != :enoent -> {:error, reason}
      _ -> :ok
    end
  end

  @doc "Write down that these servers were used in a session of Claude Code."
  @spec mark(Path.t() | nil, String.t() | nil, [String.t()]) :: :ok
  def mark(dir, session, names) when dir == nil or session == nil or names == [], do: :ok

  def mark(dir, session, names) do
    file = marks(dir, session)

    with [_ | _] = new <- names -- used_in(dir, session),
         :ok <- private(dir),
         :ok <- File.write(file, Enum.map(new, &[Jason.encode!(&1), "\n"]), [:append]),
         :ok <- File.chmod(file, 0o600) do
      :ok
    else
      [] -> :ok
      {:error, reason} -> Logger.warning("The agent's use of a server can't be kept: #{reason}")
    end
  end

  @doc """
  The servers that were used in a session of Claude Code, by any front. What can't be read
  counts as one.
  """
  @spec used_in(Path.t() | nil, String.t() | nil) :: [String.t()]
  def used_in(dir, session) when dir == nil or session == nil, do: []

  def used_in(dir, session) do
    case File.read(marks(dir, session)) do
      {:ok, text} -> text |> String.split("\n", trim: true) |> Enum.map(&server/1) |> Enum.uniq()
      {:error, reason} when reason in [:enoent, :enotdir] -> []
      {:error, _reason} -> [@some_server]
    end
  end

  defp server(line) do
    case Jason.decode(line) do
      {:ok, name} when is_binary(name) -> name
      _ -> @some_server
    end
  end

  # The id of a session is Claude Code's, so it doesn't become the name of a file as it is.
  defp marks(dir, session),
    do: Path.join(dir, Base.encode16(:crypto.hash(:sha256, session), case: :lower) <> ".used")

  @doc "The servers used in a kept conversation. Not known counts as one."
  @spec used_by(head()) :: [String.t()]
  def used_by(%{used: :unknown}), do: [@some_server]
  def used_by(%{used: names}), do: names

  # An id comes from a page, and becomes the name of a file.
  defp id?(id), do: is_binary(id) and id =~ ~r/\A[0-9a-f]{16}\z/

  defp file(dir, id), do: Path.join(dir, id <> ".json")

  defp private(dir), do: with(:ok <- File.mkdir_p(dir), do: File.chmod(dir, 0o700))

  defp head(file) do
    with {:ok, line} <- File.open(file, [:read, :binary], &IO.binread(&1, @max_head)),
         true <- is_binary(line),
         [first, _] <- String.split(line, "\n", parts: 2),
         {:ok, %{"id" => id, "at" => at, "title" => title} = head} <- Jason.decode(first),
         true <- id?(id) and Path.basename(file) == id <> ".json",
         true <- is_integer(at) and is_binary(title) do
      session = if is_binary(head["session"]), do: head["session"]
      version = if is_binary(head["version"]), do: head["version"]
      used = used(head["used"])
      guide = if is_binary(head["guide"]), do: head["guide"]

      {:ok,
       %{
         id: id,
         at: at,
         title: title,
         session: session,
         used: used,
         version: version,
         guide: guide,
         guide_gone: head["guide_gone"] == true
       }}
    else
      _ -> :error
    end
  end

  defp used(names) do
    if is_list(names) and Enum.all?(names, &is_binary/1), do: names, else: :unknown
  end

  defp entry(%{"kind" => kind} = given) do
    with {kind, fields} <- Enum.find(@fields, fn {name, _} -> to_string(name) == kind end),
         true <- Enum.all?(fields, &is_binary(given[to_string(&1)])) do
      entry = Map.new([{:kind, kind} | Enum.map(fields, &{&1, given[to_string(&1)]})])
      # Not the pictures themselves: they are kept in no file of the front.
      entry = if kind == :question, do: question(entry, given), else: entry

      [
        case kind do
          :step ->
            step(entry, given)

          :note ->
            with_text(entry, given, :tell)

          :changed ->
            Map.merge(entry, %{began: number(given["began"]), ended: number(given["ended"])})

          _ ->
            entry
        end
      ]
    else
      _ -> []
    end
  end

  defp entry(_given), do: []

  # A step that ran when the IDE ended doesn't run any more. One that used a server of the
  # person has all that was sent, and an evaluation has its code (`Claude.step/2`).
  defp step(entry, given) do
    entry = Map.put(entry, :state, @states[given["state"]] || :stopped)

    for name <- [:sent, :code],
        text = given[to_string(name)],
        is_binary(text),
        into: entry,
        do: {name, text}
  end

  defp question(entry, given) do
    entry = entry |> Map.put(:pictures, count(given)) |> with_text(given, :turn)
    entry = if entry[:turn], do: Map.put(entry, :began, number(given["began"])), else: entry

    case given do
      %{"guide" => name, "guide_gone" => true} when is_binary(name) ->
        Map.merge(entry, %{guide: name, guide_gone: true})

      %{"guide" => name} when is_binary(name) ->
        Map.put(entry, :guide, name)

      _ ->
        entry
    end
  end

  defp with_text(entry, given, name) do
    text = given[to_string(name)]
    if is_binary(text), do: Map.put(entry, name, text), else: entry
  end

  defp number(value), do: if(is_integer(value), do: value)

  defp count(%{"pictures" => count}) when is_integer(count) and count > 0, do: count
  defp count(_given), do: 0
end
