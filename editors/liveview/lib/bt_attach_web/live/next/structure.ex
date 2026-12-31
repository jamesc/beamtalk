# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.Next.Structure do
  @moduledoc """
  Creating a class, and renaming and removing classes and methods, in the Code view
  of `/next`.

  `form` is the one open form, or nil, and `structure_error` the last refusal: where
  it belongs (`:form`, `:class` or `:method`) and why (`error/2`). Each action goes to its facade operation with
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
  alias BtAttachWeb.Live.Warnings

  def init_assigns, do: %{form: nil, structure_error: nil}

  def close(socket), do: assign(socket, init_assigns())

  @doc "Open a form: a new class, a file of the project by its path, or a new name for the class or the method shown."
  def open(socket, "new-class"),
    do: open_form(socket, %{kind: :new_class, name: "", superclass: "Object"})

  def open(socket, "file"), do: open_form(socket, %{kind: :file, name: ""})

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

  @doc "Why the last action was refused, if the refusal belongs `at` this place."
  def error({at, why}, at), do: why
  def error(_error, _at), do: nil

  @doc """
  Close a form for a class or method that the page no longer shows: `/next` goes to
  another class when the one it opened on is gone.
  """
  def leave(%{assigns: %{form: %{class: class} = form, page: page, method: method}} = socket) do
    shown =
      match?(%{name: ^class}, page) and
        (form.kind == :rename_class or same_method?(method, form))

    if shown, do: socket, else: close(socket)
  end

  def leave(socket), do: socket

  defp same_method?(%{} = method, form),
    do: Map.take(method, [:class, :side, :selector]) == Map.take(form, [:class, :side, :selector])

  defp same_method?(nil, _form), do: false

  @doc "Keep what was typed, so that drawing the page again does not take it back."
  def typed(%{assigns: %{form: %{} = form}} = socket, params) do
    typed =
      for key <- [:name, :superclass],
          text = params[to_string(key)],
          Map.has_key?(form, key) and is_binary(text),
          into: %{},
          do: {key, text}

    assign(socket, :form, Map.merge(form, typed))
  end

  def typed(socket, _params), do: socket

  @doc "Do what the open form says, with what was typed in it."
  def submit(%{assigns: %{form: %{}}} = socket, params) do
    socket = typed(socket, params)

    form =
      Map.new(socket.assigns.form, fn
        {key, text} when key in [:name, :superclass] -> {key, String.trim(text)}
        other -> other
      end)

    socket = assign(socket, :form, form)

    if form.name == "", do: refused(socket, "Type a name."), else: apply_form(socket, form)
  end

  def submit(socket, _params), do: {:refused, socket}

  # The page says what the file is, or that there is none yet.
  defp apply_form(socket, %{kind: :file, name: path}),
    do: {:ok, Paths.file(path), close(socket)}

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

  defp apply_form(socket, %{kind: :rename_class, name: same, class: same}),
    do: {:ok, Paths.class(same), close(socket)}

  defp apply_form(socket, %{kind: :rename_class, class: class, name: name}) do
    case Facade.dispatch(
           :rename_class,
           %{class: class, new_name: name},
           RequestContext.build(socket)
         ) do
      {:ok, warnings} ->
        socket = Code.rename_drafts(socket, class, name)
        text = ["#{class} is now #{name}.", typed_in(socket, class)]
        done(socket, {name, nil, nil}, text, warnings)

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  defp apply_form(socket, %{
         kind: :rename_method,
         class: class,
         side: side,
         selector: same,
         name: same
       }),
       do: {:ok, Paths.method(class, side, same), close(socket)}

  defp apply_form(socket, %{kind: :rename_method, name: name} = form) do
    %{class: class, side: side, selector: selector} = form
    params = %{class: class, side: side, selector: selector, new_selector: name}

    case Facade.dispatch(:rename_method, params, RequestContext.build(socket)) do
      {:ok, warnings} ->
        text = [
          "#{selector} is now #{name}.",
          left_behind(socket, selector),
          typed_before(socket, form)
        ]

        done(socket, {class, side, name}, text, warnings)

      other ->
        refused(socket, Code.error_text(other))
    end
  end

  # A rename changes only the sends that surely mean this method (to self and super).
  defp left_behind(socket, selector) do
    case Code.count_senders(socket, selector) do
      0 -> nil
      nil -> "Which methods still send #{selector} could not be read."
      1 -> "1 method still sends #{selector}."
      n -> "#{n} methods still send #{selector}."
    end
  end

  # Its first line has the old name, so it cannot just go on under the new one.
  defp typed_before(socket, form) do
    if Code.draft?(socket.assigns.drafts, form),
      do: "What you typed for #{form.selector} and did not accept is kept under Changes."
  end

  # Left behind by `Code.rename_drafts/3`: the new name has typed text of its own.
  defp typed_in(socket, class) do
    if Enum.any?(Code.open_drafts(socket.assigns.drafts), &(&1.class == class)),
      do: "Some of what you typed for #{class} and did not accept is kept under Changes."
  end

  @doc """
  Remove the class or the method shown from the running system. `params` name what the
  question was about; when the page shows another by now, nothing is removed.
  """
  def remove(
        %{assigns: %{page: %{name: class, sections: _} = page}} = socket,
        %{"what" => "class", "class" => class}
      ) do
    case Facade.dispatch(:remove_class, %{class: class}, RequestContext.build(socket)) do
      {:ok, warnings} ->
        # What to do about a protocol's file is the workspace's to say, in a warning.
        stays = if page.protocol?, do: nil, else: " Its file stays until you delete it here."
        text = Warnings.below("#{class} is removed.#{stays}", warnings)
        {:ok, Paths.changes(), socket |> reload() |> Changes.say(text)}

      other ->
        refused(socket, :class, Code.error_text(other))
    end
  end

  def remove(
        %{assigns: %{method: %{class: class, side: side, selector: selector}}} = socket,
        %{"what" => "method", "class" => class, "side" => side, "selector" => selector}
      ) do
    case Facade.dispatch(
           :remove_method,
           %{class: class, side: side, selector: selector},
           RequestContext.build(socket)
         ) do
      {:ok, warnings} ->
        text = ["#{selector} is removed. You can undo that under Changes."]
        done(socket, {class, nil, nil}, text, warnings)

      other ->
        refused(socket, :method, Code.error_text(other))
    end
  end

  def remove(socket, _params),
    do: refused(socket, :class, "Nothing was removed: the page has changed since you clicked.")

  defp created(socket, name, path, warnings),
    do: done(socket, {name, nil, nil}, ["Created. It goes in #{path} when you save."], warnings)

  @doc """
  What the question before a class is removed says about its file. A protocol is edited in
  its file for now, so its removal is no change to save (BT-7011).
  """
  def file_stays(%{protocol?: true}), do: "Its file stays, and brings it back when it is loaded."
  def file_stays(_page), do: "Its file stays until you delete it under Changes."

  defp done(socket, {class, side, selector} = key, text, warnings) do
    to = if selector, do: Paths.method(class, side, selector), else: Paths.class(class)
    text = text |> Enum.reject(&is_nil/1) |> Enum.join(" ") |> Warnings.below(warnings)
    {:ok, to, socket |> reload() |> assign(:edit_note, %{key: key, text: text})}
  end

  defp reload(socket), do: socket |> close() |> Code.load_rows() |> Changes.load()

  defp refused(socket, at \\ :form, why),
    do: {:refused, assign(socket, :structure_error, {at, why})}
end
