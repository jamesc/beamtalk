# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Tools do
  @moduledoc """
  The inputs of each tool of `beamtalk-mcp` that does more than read, so that a question
  to the person shows what will be done and nothing else.

  `beamtalk-mcp` ignores most inputs it doesn't know, and an agent can send any. A call
  with one that is not listed here is refused (`BtAttach.Agent.Permission`), and all
  others are shown (`BtAttachWeb.Live.Next.Agent`; `base_version` in words). What the person allows is the very
  input that was shown.

  `test/fixtures/agent_tools.json` holds all tools and inputs as `beamtalk-mcp` declares
  them. A test there and one here compare it with their side.
  """

  # {what the heading names, what is shown as code, what is listed by name}
  @method ~w(class selector)
  @inputs %{
    "evaluate" => {[], ~w(code), ~w(trace timeout_secs)},
    "profile" => {[], ~w(code), ~w(top)},
    "save_method" => {@method ++ ["side"], ~w(body), ~w(base_version)},
    "try_method" => {@method ++ ["side"], ~w(body), []},
    "remove_method" => {@method, ~w(if_absent), []},
    "rename_method" => {@method, [], ~w(new_selector)},
    "save_class" => {[], ~w(source), ~w(path)},
    "change_class_comment" => {~w(class), ~w(comment base_version), []},
    "read_file" => {~w(path), [], ~w(from_line)},
    "change_file" => {~w(path), ~w(old_text new_text base_version), []},
    "remove_class" => {~w(class), [], []},
    "rename_class" => {~w(class), [], ~w(new_name)},
    "reload_class" => {~w(class), [], []},
    "unload" => {~w(class), [], []},
    "load_file" => {[], [], ~w(path)},
    "load_project" => {[], [], ~w(path include_tests force)},
    "test" =>
      {~w(class), [], ~w(file profile propertySeed propertyCases propertyReplay keep_running)},
    "interrupt" => {[], [], ~w(run)},
    "enable_tracing" => {[], [], []},
    "disable_tracing" => {[], [], []},
    "enable_stats" => {[], [], []},
    "disable_stats" => {[], [], []},
    "supervision_tree" => {[], [], ~w(scope)},
    # Refused by the workspace: it needs `save`.
    "export_traces" => {@method, [], ~w(path actor outcome min_duration_ns limit)},
    # So do these, but for a permit (`BtAttach.Agent.Operation`).
    "flush" => {@method, [], ~w(file kind confirm_destructive)},
    "commit" => {[], ~w(message), ~w(files new_branch)},
    "push" => {[], ~w(text), ~w(title)}
  }

  @doc "All of them, by tool."
  @spec inputs() :: %{String.t() => [String.t()]}
  def inputs,
    do:
      Map.new(@inputs, fn {tool, {heading, code, listed}} -> {tool, heading ++ code ++ listed} end)

  @doc "The inputs in `input` that `tool` doesn't have. Of a tool not listed here: none."
  @spec unknown(String.t(), map()) :: [String.t()]
  def unknown(tool, input) do
    case inputs() do
      %{^tool => known} -> input |> Map.keys() |> Kernel.--(known) |> Enum.sort()
      _ -> []
    end
  end

  @doc "The inputs that a heading can name."
  @spec heading(String.t()) :: [String.t()]
  def heading(tool), do: tool |> parts() |> elem(0)

  @doc "The inputs that are code or source."
  @spec code(String.t()) :: [String.t()]
  def code(tool), do: tool |> parts() |> elem(1)

  # Of a tool that is not listed, everything is listed by name.
  defp parts(tool), do: Map.get(@inputs, tool, {[], [], []})
end
