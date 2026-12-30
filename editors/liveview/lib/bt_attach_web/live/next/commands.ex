# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Commands do
  @moduledoc """
  Commands such as `:test` in the box of `/next` (BT-7358). What a line means the
  workspace says (`command` op), as it does for the terminal; this module sends the
  requests it answers with, one at a time, and draws what they give.

  `ask/3` and `step/3` run in a task of the page. Between two requests the page has the
  state, so that Stop ends a command there too.
  """

  use BtAttachWeb, :html

  alias BtAttach.Facade
  alias BtAttach.Workspace
  alias BtAttachWeb.Live.Evaluation
  alias BtAttachWeb.Live.FacadeError
  alias BtAttachWeb.Live.Next.Components
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.Warnings

  # The most rows of one result, and the most of one value.
  @rows 200
  @chars 200

  # Where a command of the terminal has its place here.
  @elsewhere %{
    ":changes" => :changes,
    ":dirty" => :changes,
    ":flush" => :changes,
    ":flush-destructive" => :changes,
    ":remove-class" => :class,
    ":rename-class" => :class,
    ":remove-method" => :class,
    ":rename-method" => :class
  }

  @doc "Whether `code` is a command: one line that starts with a colon, as no code does."
  @spec command?(String.t()) :: boolean()
  def command?(code), do: String.trim(code) =~ ~r/\A:[^\n]*\z/

  @doc """
  What the line `code` means. `requests` of the answer are still to send (`step/3`), and
  with none left it is what `Workspace.add/3` lists.
  """
  def ask(pid, code, ctx) do
    state = %{code: code, requests: [], pid: pid}

    case Facade.dispatch(:command, %{line: String.trim(code)}, ctx) do
      {:ok, %{"kind" => "run", "command" => name, "requests" => requests}} ->
        Map.merge(state, %{command: name, requests: requests})

      {:ok, %{"kind" => "commands", "commands" => commands}} ->
        list(state, runnable(commands))

      {:ok, %{"kind" => "usage", "message" => message}} ->
        Map.put(state, :error, message)

      {:ok, %{"kind" => "unknown", "command" => name} = answer} ->
        Map.put(state, :error, unknown(name, answer["nearest"]))

      {:ok, %{"command" => name}} ->
        note(state, name)

      error ->
        Map.put(state, :error, refused(error))
    end
  end

  defp unknown(name, nearest) do
    guess = if is_binary(nearest), do: " Did you mean `#{nearest}`?"
    "There is no command `#{name}`.#{guess} `:help` lists them."
  end

  defp refused({:error, reason} = error) do
    if kind(reason) == :unknown_op,
      do:
        "This workspace was started by an older Beamtalk that does not know commands. " <>
          "Stop it and start it again to use them.",
      else: failed(error)
  end

  defp refused(other), do: failed(other)

  defp kind(reason) when is_tuple(reason) and elem(reason, 0) == :beamtalk_error,
    do: elem(reason, 1)

  defp kind(reason), do: reason

  defp note(state, name) do
    {text, link} =
      case Map.get(@elsewhere, name) do
        :changes ->
          {"#{name} is a command of the terminal. Here, use the page ", :changes}

        :class ->
          {"#{name} is a command of the terminal. Here, the page of the class does it.", nil}

        nil ->
          {only_there(name), nil}
      end

    Map.merge(state, %{
      value: text <> if(link, do: "Changes.", else: ""),
      form: {:note, text, link}
    })
  end

  defp only_there(":exit"), do: ":exit leaves the terminal. Here there is nothing to leave."
  defp only_there(":interrupt"), do: "What runs is stopped with the button in the box."

  defp only_there(":recheck"),
    do: ":recheck is a command of the terminal. Here, run Workspace recheckImage."

  defp only_there(name), do: "#{name} is a command of the terminal only."

  # What the box itself can do.
  defp runnable(commands) do
    for %{"kind" => "run", "name" => name, "help" => help} <- commands do
      %{name: name, help: String.replace(help, "`", "")}
    end
  end

  defp list(state, commands) do
    Map.merge(state, %{
      value: Enum.map_join(commands, "\n", &"#{&1.name}  #{&1.help}"),
      form: {:commands, commands}
    })
  end

  @doc "Send the next of the requests. `run` is the id that a load is stopped by."
  def step(%{command: ":bindings", pid: pid} = state, _run, ctx) do
    state = %{state | requests: []}

    case Facade.dispatch(:bindings, %{session_pid: pid}, ctx) do
      bindings when is_list(bindings) ->
        rows =
          for {name, term} <- Enum.take(bindings, @rows),
              do: {name, term |> Workspace.render_term() |> brief()}

        Map.merge(state, %{
          value:
            if(rows == [],
              do: "No names yet.",
              else: Enum.map_join(rows, "\n", fn {name, value} -> "#{name} := #{value}" end)
            ),
          form: {:bindings, rows, length(bindings) - length(rows)}
        })

      error ->
        Map.put(state, :error, failed(error))
    end
  end

  # How many names go only shows before they do.
  def step(%{command: ":clear", requests: [request]} = state, run, ctx) do
    count =
      case Facade.dispatch(:bindings, %{session_pid: state.pid}, ctx) do
        bindings when is_list(bindings) -> length(bindings)
        _ -> nil
      end

    case send_request(request, %{state | requests: []}, run, ctx) do
      %{error: error} = failed when error != nil ->
        failed

      cleared ->
        text = forgot(count) <> " The Clear button above empties the list."
        Map.merge(cleared, %{value: text, form: {:note, text, nil}})
    end
  end

  def step(%{requests: [request | rest]} = state, run, ctx),
    do: send_request(request, %{state | requests: rest}, run, ctx)

  defp forgot(0), do: "There were no names to forget."
  defp forgot(1), do: "Forgot 1 name."
  defp forgot(nil), do: "Forgot the names."
  defp forgot(count), do: "Forgot #{count} names."

  # The tests run also when some files did not load, as in the terminal.
  defp send_request(%{"op" => "load-project", "include_tests" => true}, state, run, ctx) do
    case Facade.dispatch(:load_tests, %{run: run}, ctx) do
      {:ok, loaded} ->
        Map.merge(state, %{
          error: errors(loaded["errors"]),
          warnings: joined(loaded["warnings"])
        })

      # The load may still go on, and tests of a half-loaded project say nothing.
      {:error, {:unreachable, _}} = error ->
        Map.merge(state, %{requests: [], error: failed(error)})

      error ->
        Map.put(state, :error, failed(error))
    end
  end

  defp send_request(%{"op" => "load-project"}, state, run, ctx) do
    case Facade.dispatch(:load_project, %{session_pid: state.pid, run: run}, ctx) do
      {:ok, %{"summary" => summary, "classes" => classes, "errors" => errors} = loaded} ->
        classes = Enum.sort(classes)

        Map.merge(state, %{
          value: joined([summary | classes]),
          form: {:sync, summary, classes},
          error: errors(errors),
          warnings: joined(loaded["warnings"]),
          synced: errors == []
        })

      error ->
        Map.put(state, :error, failed(error))
    end
  end

  # As the page of the tests runs them: an evaluation ends its wait after 30 seconds.
  defp send_request(%{"op" => "eval", "code" => "Workspace test"}, state, run, ctx),
    do: run_tests(nil, state, run, ctx)

  defp send_request(%{"op" => "eval", "code" => "Workspace test: " <> class}, state, run, ctx),
    do: run_tests(class, state, run, ctx)

  defp send_request(%{"op" => "eval", "code" => code}, state, _run, ctx),
    do: evaluate(code, state, ctx)

  defp send_request(%{"op" => "erlang-help", "module" => module} = request, state, _run, ctx) do
    case Facade.dispatch(:erlang_help, %{module: module, function: request["function"]}, ctx) do
      {:ok, text} -> Map.merge(state, %{value: text, form: {:help, text}})
      error -> Map.put(state, :error, failed(error))
    end
  end

  defp send_request(_request, state, _run, _ctx) do
    Map.merge(state, %{
      requests: [],
      error: "This workspace is newer than the IDE, which does not know the command yet."
    })
  end

  defp run_tests(class, state, run, ctx) do
    case Facade.dispatch(:run_tests, %{class: class, run: run}, ctx) do
      {:ok, result} ->
        failed = Enum.filter(result["tests"], &(&1["status"] == "fail"))

        Map.merge(state, %{
          value:
            joined([counted(result) | Enum.map(failed, &"#{test_name(&1)}: #{&1["detail"]}")]),
          form: {:tests, counted(result), Enum.take(failed, @rows)},
          tested: {class || :all, result["tests"]}
        })

      error ->
        Map.put(state, :error, joined([state[:error], failed(error)]))
    end
  end

  defp evaluate(code, %{pid: pid} = state, ctx) do
    case Evaluation.run(pid, code, ctx) do
      {:ok, term, output, warnings} ->
        state |> given(output, warnings) |> Map.merge(answer(term, state))

      {:error, _reason, output, warnings} = error ->
        state
        |> given(output, warnings)
        |> Map.put(:error, joined([state[:error], FacadeError.render_eval_error(error)]))

      error ->
        Map.put(state, :error, joined([state[:error], failed(error)]))
    end
  end

  defp given(state, output, warnings) do
    Map.merge(state, %{
      output: if(is_binary(output) and output != "", do: output),
      warnings: joined([state[:warnings], Warnings.block(warnings)])
    })
  end

  defp answer({:beamtalk_string, text}, %{command: ":help"}) when is_binary(text),
    do: %{value: text, form: {:help, text}}

  defp answer(term, _state), do: %{value: Workspace.render_term(term)}

  defp counted(%{"total" => 0}), do: "There are no tests."

  defp counted(result) do
    total = result["total"]

    [
      "#{total} #{if total == 1, do: "test", else: "tests"}"
      | for(key <- ~w(passed failed skipped), n = result[key], n > 0, do: "#{n} #{key}")
    ]
    |> Enum.join(", ")
  end

  defp test_name(%{"class" => class, "name" => name}) when class not in [nil, "", name],
    do: "#{class} » #{name}"

  defp test_name(%{"name" => name}), do: name

  # The errors of a load, each with its file, one below the other.
  defp errors(errors) when is_list(errors) do
    errors
    |> Enum.map(fn error ->
      at =
        [field(error, "path"), field(error, "line")] |> Enum.reject(&is_nil/1) |> Enum.join(":")

      [at, field(error, "message")] |> Enum.reject(&(&1 in ["", nil])) |> Enum.join(": ")
    end)
    |> joined()
  end

  defp errors(_none), do: nil

  defp field(error, key),
    do:
      with(value when value not in [nil, :null] <- error[key], do: text(value), else: (_ -> nil))

  defp text(text) when is_binary(text), do: text
  defp text(other) when is_atom(other) or is_integer(other), do: to_string(other)
  defp text(other), do: inspect(other)

  defp joined(texts) do
    case Enum.reject(texts || [], &(&1 in [nil, ""])) do
      [] -> nil
      texts -> Enum.join(texts, "\n")
    end
  end

  defp failed({:error, reason}) do
    if kind(reason) == :interrupted, do: "Stopped.", else: FacadeError.render(reason)
  end

  defp failed(other), do: FacadeError.render({:unexpected_reply, other})

  defp brief(text) do
    line = text |> String.split("\n", parts: 2) |> hd() |> String.slice(0, @chars)
    if line == text, do: line, else: line <> "…"
  end

  # ── What is offered ─────────────────────────────────────────────────────────

  @doc """
  What completes the command `code`, typed so far: the commands with their help, or `nil`
  for what follows `:help` and `:test`, which is completed as code is (`subject/1`).
  """
  def offer(code, ctx) do
    if code =~ ~r/\A\s*:[\w?-]*\z/ do
      typed = String.trim(code)

      case Facade.dispatch(:command, %{line: ":help"}, ctx) do
        {:ok, %{"commands" => commands}} ->
          for %{name: name, help: help} <- runnable(commands),
              String.starts_with?(name, typed),
              do: %{"label" => name, "detail" => help}

        _ ->
          []
      end
    end
  end

  @doc "What a command is about, as far as it is typed."
  def subject(code) do
    case Regex.run(~r/\A\s*:(?:help|h|\?|test|t)\s+(.*)\z/s, code) do
      [_, subject] -> subject
      nil -> ""
    end
  end

  # ── What is shown ───────────────────────────────────────────────────────────

  attr :form, :any, required: true

  @doc "The answer of a command, but for a help text, which `Workspace` draws."
  def answer(%{form: {:note, text, nil}} = assigns) do
    assigns = assign(assigns, :text, text)
    ~H|<p class="note">{@text}</p>|
  end

  def answer(%{form: {:note, text, :changes}} = assigns) do
    assigns = assign(assigns, :text, text)
    ~H|<p class="note">{@text}<.link patch={Paths.changes()} class="link">Changes</.link>.</p>|
  end

  def answer(%{form: {:commands, commands}} = assigns) do
    assigns = assign(assigns, :commands, commands)

    ~H"""
    <dl class="pairs">
      <%= for command <- @commands do %>
        <dt class="mono">{command.name}</dt>
        <dd>{command.help}</dd>
      <% end %>
    </dl>
    """
  end

  def answer(%{form: {:bindings, [], _left}} = assigns), do: ~H|<p class="note">No names yet.</p>|

  def answer(%{form: {:bindings, rows, left}} = assigns) do
    assigns = assign(assigns, rows: rows, left: left)

    ~H"""
    <dl class="pairs">
      <%= for {name, value} <- @rows do %>
        <dt class="mono"><.link patch={Paths.object([name])} class="link">{name}</.link></dt>
        <dd class="mono">{value}</dd>
      <% end %>
    </dl>
    <p :if={@left > 0} class="note mute small">And {@left} more.</p>
    """
  end

  def answer(%{form: {:sync, summary, classes}} = assigns) do
    assigns = assign(assigns, summary: summary, classes: classes)

    ~H"""
    <p class="note">{@summary}</p>
    <p :if={@classes != []} class="note names">
      <.link :for={class <- @classes} patch={Paths.class(class)} class="link">{class}</.link>
    </p>
    """
  end

  def answer(%{form: {:tests, counts, failed}} = assigns) do
    assigns = assign(assigns, counts: counts, failed: failed)

    ~H"""
    <p class={["note", @failed != [] && "bad"]}>{@counts}</p>
    <div :for={test <- @failed} class="failed">
      <.link :if={to(test)} patch={to(test)} class="link mono">{test_name(test)}</.link>
      <span :if={!to(test)} class="mono">{test_name(test)}</span>
      <Components.detail text={test["detail"]} />
    </div>
    """
  end

  # A class whose tests crashed as a whole has its name for a test's.
  defp to(%{"class" => class, "name" => name}) when class not in [nil, ""] do
    if name in ["", class], do: Paths.class(class), else: Paths.method(class, "instance", name)
  end

  defp to(_test), do: nil

  @doc "What the page lists: the state without what only the run of it needs."
  def outcome(state), do: Map.drop(state, [:pid, :requests, :command, :synced, :tested])

  @doc "A command that was stopped between two requests, or in a load."
  def stopped(state), do: Map.merge(state, %{requests: [], error: "Stopped."})
end
