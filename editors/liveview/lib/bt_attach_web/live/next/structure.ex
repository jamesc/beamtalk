# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Structure do
  @moduledoc """
  Creating a class, and renaming and removing classes and methods, in the Code view
  of `/next`.

  `form` is the one open form, or nil. Each action goes to its facade operation with
  the names as parameters, and the workspace decides whether it is possible. What it
  did is a change like an edit: it runs at once, and is on disk when it is saved
  under Changes.

  The actions answer `{:ok, path, socket}`, with the page to go to, or
  `{:refused, socket}` with the reason on the page.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]

  alias BtAttach.Facade
  alias BtAttachWeb.Live.ClassNames
  alias BtAttachWeb.Live.Next.Changes
  alias BtAttachWeb.Live.Next.Code
  alias BtAttachWeb.Live.Next.Paths
  alias BtAttachWeb.Live.RequestContext

  def init_assigns, do: %{form: nil, structure_error: nil}

  def close(socket), do: assign(socket, init_assigns())

  @doc "Open a form: a new class, or a new name for the class or the method shown."
  def open(socket, "new-class"),
    do: open_form(socket, %{kind: :new_class, name: "", superclass: "Object"})

  def open(%{assigns: %{page: %{name: class, sections: _}}} = socket, "rename-class"),
    do: open_form(socket, %{kind: :rename_class, class: class, name: class})

  def open(%{assigns: %{method: %{selector: selector} = m}} = socket, "rename-method"),
    do:
      open_form(socket, %{
        kind: :rename_method,
        class: m.class,
        side: m.side,
        selector: selector,
        name: selector
      })

  def open(socket, _what), do: socket

  defp open_form(socket, form), do: assign(socket, form: form, structure_error: nil)

  @doc "Do what the open form says, with what was typed in it."
  def submit(%{assigns: %{form: form}} = socket, params) when form != nil do
    typed =
      for key <- [:name, :superclass],
          Map.has_key?(form, key),
          into: %{},
          do: {key, field(params, key)}

    form = Map.merge(form, typed)
    socket = assign(socket, :form, form)

    if form.name == "", do: refused(socket, "Type a name."), else: apply_form(socket, form)
  end

  def submit(socket, _params), do: {:refused, socket}

  defp field(params, key) do
    case params[to_string(key)] do
      text when is_binary(text) -> String.trim(text)
      _ -> ""
    end
  end

  # The only one whose names become source, so they must be names and nothing else.
  defp apply_form(socket, %{kind: :new_class, name: name, superclass: superclass}) do
    cond do
      not ClassNames.valid?(name) ->
        refused(
          socket,
          "A class name starts with a capital letter and has only letters, digits and _."
        )

      not ClassNames.valid?(superclass) ->
        refused(socket, "Name the class it extends, for example Object or Actor.")

      Enum.any?(socket.assigns.rows, &(&1["name"] == name)) ->
        refused(socket, "There is a class #{name} already.")

      true ->
        params = %{source: "#{superclass} subclass: #{name}", path: ClassNames.source_path(name)}

        case Facade.dispatch(:new_class, params, RequestContext.build(socket)) do
          {:ok, path} -> created(socket, name, path, [])
          {:ok, path, warnings} -> created(socket, name, path, warnings)
          other -> refused(socket, Code.error_text(other))
        end
    end
  end

  defp apply_form(socket, %{name: same, class: same} = _form),
    do: {:ok, Paths.class(same), close(socket)}

  defp apply_form(socket, %{kind: :rename_class, class: class, name: name}) do
    case Facade.dispatch(
           :rename_class,
           %{class: class, new_name: name},
           RequestContext.build(socket)
         ) do
      {:ok, warnings} ->
        done(socket, {name, nil, nil}, ["#{class} is now #{name}." | warnings])

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  defp apply_form(socket, %{class: class, side: side, selector: same, name: same}),
    do: {:ok, Paths.method(class, side, same), close(socket)}

  defp apply_form(socket, %{kind: :rename_method, name: name} = form) do
    %{class: class, side: side, selector: selector} = form
    params = %{class: class, side: side, selector: selector, new_selector: name}

    case Facade.dispatch(:rename_method, params, RequestContext.build(socket)) do
      {:ok, warnings} ->
        text = ["#{selector} is now #{name}.", left_behind(socket, selector) | warnings]
        done(socket, {class, side, name}, text)

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  # A rename changes only the sends that surely mean this method (to self and super).
  defp left_behind(socket, selector) do
    case Code.count_senders(socket, selector) do
      0 -> nil
      1 -> "1 method still sends #{selector}."
      n -> "#{n} methods still send #{selector}."
    end
  end

  @doc "Remove the class or the method shown from the running system."
  def remove(%{assigns: %{page: %{name: class, sections: _}}} = socket, "class") do
    case Facade.dispatch(:remove_class, %{class: class}, RequestContext.build(socket)) do
      {:ok, warnings} ->
        text =
          sentence(["#{class} is removed. Its file stays until you delete it here." | warnings])

        {:ok, Paths.changes(), socket |> reload() |> Changes.say(text)}

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  def remove(
        %{assigns: %{method: %{class: class, side: side, selector: selector}}} = socket,
        "method"
      ) do
    case Facade.dispatch(
           :remove_method,
           %{class: class, side: side, selector: selector},
           RequestContext.build(socket)
         ) do
      {:ok, warnings} ->
        text = ["#{selector} is removed. You can undo that under Changes." | warnings]
        done(socket, {class, nil, nil}, text)

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  def remove(socket, _what), do: {:refused, socket}

  defp created(socket, name, path, warnings),
    do: done(socket, {name, nil, nil}, ["Created. It goes in #{path} when you save." | warnings])

  defp done(socket, {class, side, selector} = key, text) do
    to = if selector, do: Paths.method(class, side, selector), else: Paths.class(class)
    {:ok, to, socket |> reload() |> assign(:edit_note, %{key: key, text: sentence(text)})}
  end

  defp reload(socket), do: socket |> close() |> Code.load_rows() |> Changes.load()

  defp sentence(parts), do: parts |> Enum.reject(&is_nil/1) |> Enum.join(" ")

  defp refused(socket, why), do: {:refused, assign(socket, :structure_error, why)}
end
