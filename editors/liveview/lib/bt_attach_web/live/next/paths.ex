# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Paths do
  @moduledoc """
  The address of every place in `/next`. A selector or an object key can hold
  any character (`/`, `+`, a space), so each part is encoded whole.
  """

  @root "/next"

  def code, do: @root
  def class(class), do: join(["code", class])
  def method(class, side, selector), do: join(["code", class, side, selector])
  def erlang(class), do: join(["erlang", class])
  def erlang(class, side, selector), do: join(["erlang", class, side, selector])
  def module(module), do: join(["module", module])
  def alias(name), do: join(["alias", name])
  def package(name), do: join(["package", name])
  def text(name), do: join(["text", name])
  @doc "A file of the project that isn't code, by its path there."
  def file(path), do: join(["file" | String.split(path, "/", trim: true)])
  def uses(selector), do: join(["uses", selector])
  def objects, do: join(["objects"])
  def object(path) when is_list(path), do: join(["objects" | path])
  def processes, do: join(["processes"])
  def transcript, do: join(["transcript"])
  def changes, do: join(["changes"])

  @doc "What was changed for one question to the agent."
  def changes(turn), do: changes() <> "?" <> URI.encode_query(turn: turn)

  def tests, do: join(["tests"])
  def settings, do: join(["settings"])
  def tests(class), do: join(["tests", class])

  defp join(parts),
    do:
      Enum.join(
        [@root | Enum.map(parts, &URI.encode(&1, fn c -> URI.char_unreserved?(c) end))],
        "/"
      )
end
