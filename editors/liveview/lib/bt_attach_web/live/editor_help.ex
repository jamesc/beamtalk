# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.EditorHelp do
  @moduledoc """
  What a code editor asks for while one types: completions (BT-2544), what a name is
  (BT-2555), what is wrong (BT-2556), and which message a word belongs to (BT-2666). Asked in
  the session of the page, so that its names are known. All only read and run no code, so an
  Observer has them too.

  Each answers what the editor is to be told, never an error: without a session, when it is
  refused, or when the workspace doesn't answer, there is nothing to show. The editor waits for
  a pause before it asks, as an answer that is left out would leave it waiting.
  """

  alias BtAttach.Facade
  alias BtAttachWeb.Live.RequestContext

  @doc "What can follow `code`, the line up to the caret."
  def complete(socket, params) do
    with {asked, ctx} <- question(socket, params),
         {:ok, list} when is_list(list) <- Facade.dispatch(:complete, asked, ctx) do
      %{"completions" => list}
    else
      _ -> %{"completions" => []}
    end
  end

  @doc """
  What the name at the end of `code` is, as HTML in which only our own tags are markup
  (BT-4344). `within` says the class and side that `self` is (BT-4463): from what the page has
  open, never from the browser.
  """
  def hover(socket, params, within) do
    with {asked, ctx} <- question(socket, params),
         asked = asked |> Map.merge(around(params)) |> Map.merge(within),
         {:ok, docs} when is_binary(docs) <- Facade.dispatch(:hover, asked, ctx) do
      %{"hover" => html(docs)}
    else
      _ -> %{"hover" => ""}
    end
  end

  @doc """
  What is wrong in `code`. Its `"mode"` says whether it is a method (BT-2569); the facade takes
  no other than it knows. `source_path` is the file it is from, for that project's rules
  (BT-4583): never from the browser, which could name any file.
  """
  def diagnostics(socket, params, source_path \\ nil) do
    with {asked, ctx} <- question(socket, params),
         asked = Map.merge(asked, %{mode: Map.get(params, "mode"), source_path: source_path}),
         {:ok, list} when is_list(list) <- Facade.dispatch(:diagnostics, asked, ctx) do
      %{"diagnostics" => list}
    else
      _ -> %{"diagnostics" => []}
    end
  end

  @doc """
  The selector of the message that the clicked `token` is part of, or nil (BT-2666). A part
  with a colon stands for the whole of `fetch:options:`; which one that is, the workspace says,
  as for hover (BT-4343), so a string, a comment or a message over two lines is no special case.
  """
  def selector(socket, token, params) do
    cond do
      token == "" ->
        nil

      String.ends_with?(token, ":") ->
        context = Map.put(around(params), :code, text(params, "code"))

        case Facade.dispatch(:keyword_selector, context, RequestContext.build(socket)) do
          {:value, %{"selector" => selector}} when is_binary(selector) -> selector
          _ -> nil
        end

      true ->
        token
    end
  end

  defp question(%{assigns: %{session_pid: pid}} = socket, %{"code" => code})
       when is_pid(pid) and is_binary(code),
       do: {%{session_pid: pid, code: code}, RequestContext.build(socket)}

  defp question(_socket, _params), do: nil

  # The lines above and the rest after the name, for a part of a longer message (BT-4343).
  defp around(params), do: %{before: text(params, "before"), suffix: text(params, "suffix")}

  defp html(docs) do
    case BtAttach.DocFormat.to_html(docs) do
      nil -> ""
      safe -> Phoenix.HTML.safe_to_string(safe)
    end
  end

  defp text(params, key) do
    case Map.get(params, key) do
      text when is_binary(text) -> text
      _ -> ""
    end
  end
end
