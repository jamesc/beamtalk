# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.Agent.PictureTest do
  use ExUnit.Case, async: true

  alias BtAttach.Agent.{ClosedFiles, Picture}

  @png <<0x89, "PNG\r\n", 0x1A, "\n", 0, 0>>

  test "the kind is in the bytes, whatever the name says" do
    for {data, kind} <- [
          {@png, "image/png"},
          {<<0xFF, 0xD8, 0xFF, 0xE0>>, "image/jpeg"},
          {"GIF87a..", "image/gif"},
          {"GIF89a..", "image/gif"},
          {"RIFF1234WEBPVP8 ", "image/webp"}
        ],
        do: assert({:ok, %{kind: ^kind, data: ^data}} = Picture.read("a.txt", data))

    for data <- [
          "",
          "-----BEGIN PRIVATE KEY-----",
          "<svg></svg>",
          "RIFF1234WAVE",
          "GIF88a",
          "%PDF-1.7"
        ],
        do: assert(Picture.read("key.png", data) == {:error, :no_picture})
  end

  test "its bytes are in no report of a crash" do
    {:ok, picture} = Picture.read("a.png", @png)
    assert inspect(%{state: picture}) =~ "a.png"
    refute inspect(%{state: picture}) =~ "data"
  end

  test "no side is longer than what the provider takes, in each kind" do
    webp = fn form, data -> "RIFF1234WEBP" <> form <> data end
    # A JPEG can have other parts before its size.
    jpeg = fn w, h ->
      <<0xFF, 0xD8, 0xFF, 0xE0, 4::16, 1, 2, 0xFF, 0xC2, 9::16, 8, h::16, w::16>>
    end

    for {w, h, result} <- [{8000, 8000, :ok}, {8001, 1, :too_wide}, {1, 8001, :too_wide}],
        data <- [
          <<0x89, "PNG\r\n", 0x1A, "\n", 13::32, "IHDR", w::32, h::32>>,
          <<"GIF89a", w::little-16, h::little-16>>,
          jpeg.(w, h),
          webp.("VP8 ", <<0::32, 0::24, 0x9D, 1, 0x2A, w::little-16, h::little-16>>),
          webp.("VP8L", <<0::32, 0x2F, w - 1 + (h - 1) * 16_384::little-32>>),
          webp.("VP8X", <<0::64, w - 1::little-24, h - 1::little-24>>)
        ] do
      case Picture.read("a", data) do
        {:ok, _} -> assert result == :ok
        {:error, why} -> assert why == result
      end
    end

    # One that is cut off, or says nonsense, ends.
    for n <- 3..12, do: assert({:ok, _} = Picture.read("a", binary_part(jpeg.(9000, 1), 0, n)))
    assert {:ok, _} = Picture.read("a", <<0xFF, 0xD8, 0xFF, 0xE0, 0::16, 0xFF, 0xE0, 0::16>>)
  end

  test "a file that is closed to the agent doesn't go as a picture either" do
    for name <- ["server.pem", ".ENV", ".env.png", "id_rsa"],
        do: assert(Picture.read(name, @png) == {:error, :closed})

    for name <- ["env.png", "Screenshot 1.png", ".env.example", "pem.png"],
        do: assert({:ok, _} = Picture.read(name, @png))

    assert ClosedFiles.closed_name?("plan-7.png", ["plan-?.png"])
    refute ClosedFiles.closed_name?("plan-7.png", ["secrets/**", "plan.png", "plan-?.jpg"])

    for {name, pattern} <- [
          {"token7.png", "token[0-9].png"},
          {"vault.kdbx", "*.[kK][dD][bB]x"},
          {"tokenx.png", "token[!0-9].png"},
          {"token].png", "token[]a].png"},
          {"token^.png", "token[a^].png"},
          {"token-.png", "token[a-].png"},
          {"token\\.png", "token[\\\\].png"},
          {"token7.png", "token[[:digit:]].png"},
          {"token_.png", "token[[:digit:]_].png"},
          {"private.png", "**/private.png"},
          {"private.png", "/private.png"},
          {"a*b.png", "a\\*b.png"},
          {"a[b.png", "a[b.png"},
          {"schlu\u0308ssel.png", "schl\u00fcssel.png"}
        ],
        do: assert(ClosedFiles.closed_name?(name, [pattern]), pattern)

    for {name, pattern} <- [
          {"tokenx.png", "token[0-9].png"},
          {"token7.png", "token[!0-9].png"},
          {"tokenb.png", "token[a\\-c].png"},
          {"axb.png", "a\\*b.png"},
          {"token7.png", "token[9-0].png"},
          {"tokenx.png", "token[[:digit:]].png"}
        ],
        do: refute(ClosedFiles.closed_name?(name, [pattern]), pattern)
  end

  test "it has a largest size" do
    full = @png <> :binary.copy("x", Picture.max_bytes() - byte_size(@png))
    assert {:ok, picture} = Picture.read("a", full)
    assert byte_size(Base.encode64(picture.data)) <= 5_000_000
    assert Picture.read("a", full <> "x") == {:error, :too_large}
  end
end
