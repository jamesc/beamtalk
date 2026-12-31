# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.RepositoryFilesTest do
  use ExUnit.Case, async: true

  alias BtAttach.RepositoryFiles

  @commit String.duplicate("4f", 20)

  defp resolve(link, facts) do
    RepositoryFiles.resolver(%{
      address: facts[:address],
      fetched_from: facts[:fetched_from],
      commit: facts[:commit],
      directory: facts[:directory]
    }).(link)
  end

  defp github(link), do: resolve(link, address: "https://github.com/me/http")

  test "a link leads to the file at the commit the package was built from" do
    facts = [
      address: "https://github.com/Me/http.git",
      fetched_from: "https://github.com/me/http",
      commit: @commit
    ]

    assert resolve("docs/guide.md", facts) ==
             "https://github.com/Me/http/blob/#{@commit}/docs/guide.md"

    # The commit is of another repository, or is none.
    for other <- [[fetched_from: "https://github.com/you/http"], [commit: "main/../../../x"]] do
      assert resolve("a.md", Keyword.merge(facts, other)) ==
               "https://github.com/Me/http/blob/HEAD/a.md"
    end
  end

  test "each host has its files somewhere else" do
    for {address, file} <- [
          {"https://gitlab.com/a/b/c", "https://gitlab.com/a/b/c/-/blob/#{@commit}/x.md"},
          {"https://bitbucket.org/a/b/", "https://bitbucket.org/a/b/src/#{@commit}/x.md"},
          {"https://codeberg.org/a/b", "https://codeberg.org/a/b/src/commit/#{@commit}/x.md"},
          # Not known, so it is the page of the repository.
          {"https://git.example.test/a/b", "https://git.example.test/a/b"},
          {"https://github.com/a/b/tree/main/c", "https://github.com/a/b/tree/main/c"},
          {"https://github.com:8443/a/b", "https://github.com:8443/a/b"}
        ] do
      facts = [address: address, fetched_from: address, commit: @commit]
      assert resolve("x.md", facts) == file
    end

    assert resolve("x.md", address: "https://codeberg.org/a/b") == "https://codeberg.org/a/b"
  end

  test "a path is one from the top of the repository, and stays in it" do
    files = "https://github.com/me/http/blob/HEAD/"
    assert github("./docs//a.md#use") == files <> "docs/a.md#use"
    assert github("/docs/../a.png?raw=true") == files <> "a.png"
    assert github("#usage") == files <> "README.md#usage"
    assert github("a b\"<é%20.md") == files <> "a%20b%22%3C%C3%A9%20.md"

    for out <- [
          "../x",
          "docs/../../x",
          "%2e%2E/x",
          ".%2e/x",
          "a/..%2f../x",
          "..\\x",
          "//evil.test/x",
          "a\nb",
          "a%0d%0ab"
        ],
        do: assert(github(out) == nil, out)
  end

  test "in a package below the top a path counts from its directory" do
    facts = [address: "https://github.com/me/mono", directory: "libs/http"]
    files = "https://github.com/me/mono/blob/HEAD/"
    assert resolve("docs/guide.md", facts) == files <> "libs/http/docs/guide.md"
    assert resolve("../other/README.md#a", facts) == files <> "libs/other/README.md#a"
    assert resolve("../../LICENSE", facts) == files <> "LICENSE"
    assert resolve("/docs/guide.md", facts) == files <> "docs/guide.md"
    assert resolve("#usage", facts) == files <> "libs/http/README.md#usage"
    assert resolve("../../../x", facts) == nil
    assert resolve("/../x", facts) == nil

    # A directory can be called anything, and is no address yet.
    odd = Keyword.put(facts, :directory, "a b/%2e%2e/c#?")
    assert resolve("x.md", odd) == files <> "a%20b/%252e%252e/c%23%3F/x.md"

    # The build makes none of these.
    for none <- ["", "/", "../x", "a/../../b", "a//b", String.duplicate("a", 501)] do
      assert resolve("x.md", Keyword.put(facts, :directory, none)) == files <> "x.md"
    end
  end

  test "a whole address stays as it is" do
    for address <- ["https://x.test/a?b#c", "mailto:a@b.test", "javascript:alert(1)"],
        do: assert(github(address) == address)
  end

  test "without a repository a path leads nowhere" do
    for address <- [
          nil,
          "http://github.com/a/b",
          "https://me:pw@github.com/a/b",
          "ssh://x/y",
          "https://github.com/a/..",
          "https://github.com/a/%2E./b",
          "https://github.com/a/" <> String.duplicate("b", 500)
        ] do
      facts = [address: address, fetched_from: "https://github.com/a/b", commit: @commit]
      assert resolve("a.md", facts) == nil
      assert resolve("#a", facts) == nil
      assert resolve("https://x.test/", facts) == "https://x.test/"
    end
  end
end
