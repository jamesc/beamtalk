# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.Picture do
  @moduledoc """
  A picture that goes to the agent with a question (BT-7342).

  Its kind is read from its first bytes. What a browser says of a file is only its name, and
  a file with keys that is called `key.png` would go to the model's provider.

  A picture is in the memory of the front until its question is sent, and in no file of the
  front. What the agent got is then in Claude Code's own record of the conversation.
  """

  alias BtAttach.Agent.ClosedFiles

  # 5 MB in the form in which it is sent. Some providers take no more.
  @max_bytes 3_750_000
  @max_count 5
  # In pixels. The provider refuses more, and then each later question, too, as the picture
  # stays in the conversation.
  @max_side 8000
  @extensions ~w(.png .jpg .jpeg .gif .webp)

  # Not the bytes: the report of a crash goes to the log.
  @derive {Inspect, except: [:data]}
  @enforce_keys [:name, :kind, :data]
  defstruct [:id, :name, :kind, :data]

  @typedoc "`:id` is only for the page that has it in its box."
  @type t :: %__MODULE__{id: String.t() | nil, name: String.t(), kind: String.t(), data: binary()}

  def max_bytes, do: @max_bytes
  def max_count, do: @max_count
  def extensions, do: @extensions

  @doc "The picture in `data`, or why it can't be sent."
  @spec read(String.t(), binary()) ::
          {:ok, t()} | {:error, :too_large | :closed | :no_picture | :too_wide}
  def read(_name, data) when byte_size(data) > @max_bytes, do: {:error, :too_large}

  def read(name, data) do
    kind = kind(data)

    cond do
      ClosedFiles.closed_name?(name) -> {:error, :closed}
      kind == nil -> {:error, :no_picture}
      Enum.max(sides(data)) > @max_side -> {:error, :too_wide}
      # The bytes of an upload are part of a larger binary otherwise, which would stay, too.
      true -> {:ok, %__MODULE__{name: name(name), kind: kind, data: :binary.copy(data)}}
    end
  end

  defp name(name), do: String.slice(name, 0, 100)

  defp kind(<<0x89, "PNG\r\n", 0x1A, "\n", _::binary>>), do: "image/png"
  defp kind(<<0xFF, 0xD8, 0xFF, _::binary>>), do: "image/jpeg"
  defp kind(<<"GIF8", v, "a", _::binary>>) when v in ~c"79", do: "image/gif"
  defp kind(<<"RIFF", _::32, "WEBP", _::binary>>), do: "image/webp"
  defp kind(_data), do: nil

  # Width and height. What says neither is left to the provider.
  defp sides(<<0x89, "PNG\r\n", 0x1A, "\n", _::32, "IHDR", w::32, h::32, _::binary>>),
    do: [w, h]

  defp sides(<<"GIF8", _::16, w::little-16, h::little-16, _::binary>>), do: [w, h]

  defp sides(<<"RIFF", _::32, "WEBPVP8X", _::64, w::little-24, h::little-24, _::binary>>),
    do: [w + 1, h + 1]

  defp sides(<<"RIFF", _::32, "WEBPVP8L", _::32, 0x2F, bits::little-32, _::binary>>),
    do: [rem(bits, 16_384) + 1, rem(div(bits, 16_384), 16_384) + 1]

  defp sides(<<"RIFF", _::32, "WEBPVP8 ", _::80, w::little-16, h::little-16, _::binary>>),
    do: [rem(w, 16_384), rem(h, 16_384)]

  defp sides(<<0xFF, 0xD8, rest::binary>>), do: jpeg(rest)
  defp sides(_data), do: [0]

  # A JPEG is a row of parts. The size is in the one that begins the picture itself.
  defp jpeg(<<0xFF, 0xFF, rest::binary>>), do: jpeg(<<0xFF, rest::binary>>)

  defp jpeg(<<0xFF, mark, _::24, h::16, w::16, _::binary>>)
       when mark in 0xC0..0xCF and mark not in [0xC4, 0xC8, 0xCC],
       do: [w, h]

  defp jpeg(<<0xFF, _mark, long::16, rest::binary>>) when long - 2 <= byte_size(rest) do
    jpeg(binary_part(rest, max(long - 2, 0), byte_size(rest) - max(long - 2, 0)))
  end

  defp jpeg(_data), do: [0]

  @doc "A picture as an address, for the page."
  @spec address(t()) :: String.t()
  def address(picture), do: "data:#{picture.kind};base64," <> Base.encode64(picture.data)
end
