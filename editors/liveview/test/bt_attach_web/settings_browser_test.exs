# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.SettingsBrowserTest do
  @moduledoc """
  What only a browser can show about the settings page of `/next` (BT-7483): its key, and how the
  page looks, which is kept in the browser. Setup and gates are those of
  `BtAttachWeb.WorkspaceBrowserTest`.
  """
  use PhoenixTest.Playwright.Case, async: false

  @moduletag :workspace
  @moduletag :playwright
  @moduletag :tmp_dir

  setup %{tmp_dir: dir} do
    :ok = BtAttach.Workspace.connect()
    before = System.get_env("BT_IDE_CONFIG")
    System.put_env("BT_IDE_CONFIG", Path.join(dir, "ide.toml"))
    on_exit(fn -> System.put_env(%{"BT_IDE_CONFIG" => before}) end)
  end

  @look """
  (() => {
    const root = document.documentElement
    const on = [...document.querySelectorAll("#settings-look .on")].map((b) => b.innerText)
    return [root.hasAttribute("data-dark"), getComputedStyle(document.body).backgroundColor, on,
      getComputedStyle(document.querySelector("#page")).zoom]
  })()
  """

  test "a key opens the page, and the look is there before the page is drawn", %{conn: conn} do
    conn
    |> visit("/next/code/Set")
    |> assert_has(".phx-connected h1", text: "Set")
    |> press("body", "Control+,")
    |> assert_has("h1", text: "Settings")
    |> evaluate(@look, fn [dark, _, on, zoom] ->
      refute dark
      assert on == ["As the system", "Normal"]
      assert zoom == "1"
    end)
    |> click("#settings-look button", "Dark")
    |> click("#settings-look button", "Large")
    |> evaluate(@look, fn [dark, colour, on, zoom] ->
      assert dark
      assert colour == "rgb(21, 23, 26)"
      assert on == ["Dark", "Large"]
      assert zoom == "1.15"
    end)
    |> visit("/next/settings")
    |> assert_has("#settings-look .on", text: "Dark")
    |> evaluate(@look, fn [dark, _, on, _] -> assert {dark, on} == {true, ["Dark", "Large"]} end)
    |> click("#settings-look button", "As the system")
    |> click("#settings-look button", "Normal")
    |> evaluate("document.cookie", fn kept -> refute kept =~ "bt_look" or kept =~ "bt_size" end)
  end

  test "a click writes the file and shows what it says then", %{conn: conn, tmp_dir: dir} do
    conn
    |> visit("/next/settings")
    |> assert_has(".phx-connected h1", text: "Settings")
    |> click(".seg[aria-label='Start in'] button", "Auto")
    |> assert_has(".seg[aria-label='Start in'] .on", text: "Auto")
    |> assert_has(".settings", text: "nobody asks you first")

    assert File.read!(Path.join(dir, "ide.toml")) =~ ~s(start = "auto")
  end

  for {where, width} <- [{"a desk", 1280}, {"a phone", 390}] do
    @tag browser_context_opts: [viewport: %{width: width, height: 800}]
    test "nothing is wider than the page on #{where}, with large text, too", %{conn: conn} do
      conn
      |> visit("/next/settings")
      |> assert_has(".phx-connected h1", text: "Settings")
      |> click("#settings-look button", "Large")
      |> evaluate(
        """
        (() => {
          const page = document.querySelector("#page")
          const { right } = page.getBoundingClientRect()
          const out = [...page.querySelectorAll(".settings *:not(.sr)")]
            .filter((e) => e.getBoundingClientRect().right > right + 1).map((e) => e.outerHTML)
          return [out, document.documentElement.scrollWidth <= innerWidth,
            document.documentElement.scrollHeight <= innerHeight]
        })()
        """,
        &assert(&1 == [[], true, true])
      )
    end
  end
end
