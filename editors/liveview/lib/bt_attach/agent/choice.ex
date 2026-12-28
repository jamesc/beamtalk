# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Choice do
  @moduledoc """
  Which model the agent uses, and how hard it thinks (BT-7341).

  A choice has a `:model` and an `:effort`. `nil` in it is *Default*: what `ide.toml`
  says, and if it says nothing, what Claude Code uses for the account:

      [agent]
      model = "opus"      # a short name, or a full one of Claude Code
      effort = "high"

  The panel offers Claude Code's short names only. They follow its newest models, so no
  list of versions has to be kept here. What was chosen is remembered in a file of the
  front, not in `ide.toml`, which belongs to the person.
  """

  alias BtAttach.BeamtalkHome

  require Logger

  @models ~w(opus sonnet haiku)
  @efforts ~w(low medium high xhigh max)
  @none %{model: nil, effort: nil}

  @type t :: %{model: String.t() | nil, effort: String.t() | nil}

  @spec models() :: [String.t()]
  def models, do: @models

  @spec efforts() :: [String.t()]
  def efforts, do: @efforts

  @spec none() :: t()
  def none, do: @none

  @doc "Whether the panel may choose this."
  @spec offered?(term()) :: boolean()
  def offered?(%{model: model, effort: effort}),
    do: model in [nil | @models] and effort in [nil | @efforts]

  @doc "What *Default* stands for, or a sentence for a setting that can't be meant."
  @spec default(String.t() | nil, String.t() | nil) :: {:ok, t()} | {:error, String.t()}
  def default(
        model \\ Application.get_env(:bt_attach, :agent_model),
        effort \\ Application.get_env(:bt_attach, :agent_effort)
      ) do
    cond do
      # It becomes an argument of a command line, so it can't look like an option.
      model && not (model =~ ~r/\A[A-Za-z0-9][\w.:\/@\[\]-]*\z/) ->
        {:error, "The agent's model can't be called #{inspect(model)}."}

      effort && effort not in @efforts ->
        {:error,
         "The agent's effort has to be one of #{Enum.join(@efforts, ", ")}, not #{inspect(effort)}."}

      true ->
        {:ok, %{model: model, effort: effort}}
    end
  end

  @doc """
  What Claude Code is told. The model is always named: a resumed conversation would
  otherwise go on with the model it had before, also after a change back to *Default*.
  """
  @spec given(t(), t()) :: t()
  def given(choice, default),
    do: %{
      model: choice.model || default.model || "default",
      effort: choice.effort || default.effort
    }

  @doc "Where a choice is remembered, or nil without a home directory."
  @spec path() :: String.t() | nil
  def path, do: if(root = BeamtalkHome.root_dir(), do: Path.join(root, "ide-agent.json"))

  @doc "The remembered choice. Whatever can't be read or isn't offered (any more) is *Default*."
  @spec read(String.t() | nil) :: t()
  def read(nil), do: @none

  def read(path) do
    with {:ok, body} <- File.read(path),
         {:ok, %{} = saved} <- Jason.decode(body) do
      Map.new([model: @models, effort: @efforts], fn {name, offered} ->
        value = saved[to_string(name)]
        {name, if(value in offered, do: value)}
      end)
    else
      _ -> @none
    end
  end

  @doc "Remember a choice. It counts for now also if that fails."
  @spec write(String.t() | nil, t()) :: :ok
  def write(nil, _choice), do: :ok

  def write(path, choice) do
    with :ok <- File.mkdir_p(Path.dirname(path)),
         :ok <- File.write(path, Jason.encode!(choice)) do
      :ok
    else
      {:error, reason} ->
        Logger.warning("The agent's model could not be remembered in #{path}: #{reason}")
    end
  end
end
