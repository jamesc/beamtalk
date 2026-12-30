# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.RepositoryFiles do
  @moduledoc """
  Where the links of a package's README lead (BT-7474). `docs/guide.md` in it is a file of
  the package's repository, which isn't there offline, so the link leads to the file on the
  repository's page: at the commit that the package was built from if that is known, else at
  the newest one.

  The package is taken to be at the top of its repository, since the build doesn't record
  its directory there. For one in a directory below, such a link leads to the wrong file (BT-7514).

  Where a file is on the page is known of a few hosts. On another one such a link leads to the
  page of the repository. Without a repository it is no link.

  The authors of the package wrote both the README and the address of the repository, so an
  address that this makes never leaves the page of that repository. Every link in the README
  has that address in it, so one that is very long counts as none.
  """

  @longest 500

  @type repository :: %{
          address: String.t() | nil,
          fetched_from: String.t() | nil,
          commit: String.t() | nil
        }

  @doc """
  What the address of a link in the package's README leads to, or `nil` for nowhere.

  `fetched_from` is the page of the repository that `beamtalk.lock` names, and `commit` is one
  of that repository. So it says nothing if the package gives another as its own.
  """
  @spec resolver(repository()) :: (String.t() -> String.t() | nil)
  def resolver(%{address: address, fetched_from: fetched_from, commit: commit}) do
    page = if address && usable?(address), do: page(address)
    commit = if page && fetched_from && same?(page, page(fetched_from)), do: sha(commit)
    files = page && files(page, commit)
    &resolve(&1, page, files)
  end

  @doc "Whether it is a plain `https` address, without a user name in it."
  @spec web?(String.t()) :: boolean()
  def web?(address) do
    match?(
      {:ok, %URI{scheme: "https", host: host, userinfo: nil}} when host not in [nil, ""],
      URI.new(address)
    )
  end

  # With `..` in its path it would lead to another page than it says.
  defp usable?(address) do
    byte_size(address) <= @longest and web?(address) and
      not (address =~ ~r/\/(\.|%2e){1,2}([\/?#]|\z)/i)
  end

  defp page(address),
    do: address |> String.trim_trailing("/") |> String.replace_suffix(".git", "")

  defp same?(one, other), do: String.downcase(one) == String.downcase(other)

  defp sha(commit) when is_binary(commit),
    do: if(commit =~ ~r/\A[0-9a-f]{40}([0-9a-f]{24})?\z/, do: commit)

  defp sha(_none), do: nil

  # What comes before the path of a file, or `nil` if that isn't known.
  defp files(page, commit) do
    uri = URI.parse(page)
    names = String.split(uri.path || "", "/", trim: true)
    plain = uri.query == nil and uri.fragment == nil and uri.port == 443

    case {plain && String.downcase(uri.host), names} do
      {"github.com", [_, _]} -> "#{page}/blob/#{commit || "HEAD"}/"
      {"bitbucket.org", [_, _]} -> "#{page}/src/#{commit || "HEAD"}/"
      {"codeberg.org", [_, _]} when commit != nil -> "#{page}/src/commit/#{commit}/"
      {"gitlab.com", [_, _ | _]} -> if "-" not in names, do: "#{page}/-/blob/#{commit || "HEAD"}/"
      _ -> nil
    end
  end

  defp resolve(address, page, files) do
    cond do
      # A whole address. `DocFormat` makes a link of a web or mail address only.
      address =~ ~r/\A[a-z][a-z0-9+.-]*:/i -> address
      page == nil or address =~ ~r/\A\/\/|[\\\x00-\x1F\x7F]|%(?:2f|5c|0|1)/i -> nil
      true -> file(address, page, files)
    end
  end

  defp file(address, page, files) do
    [address | fragment] = String.split(address, "#", parts: 2)
    [path | _query] = String.split(address, "?", parts: 2)

    case path |> String.split("/") |> inside([]) do
      nil -> nil
      _names when files == nil -> page
      # `#usage` is a place in the README itself.
      [] when path == "" -> files <> "README.md" <> anchor(fragment)
      names -> files <> Enum.map_join(names, "/", &encoded/1) <> anchor(fragment)
    end
  end

  # The names of a path without its dots, or `nil` if it leads out of the repository. A
  # browser takes `%2e` for a dot, too.
  defp inside([], names), do: Enum.reverse(names)

  defp inside([name | rest], names) do
    case {String.replace(name, ~r/%2e/i, "."), names} do
      {here, _} when here in ["", "."] -> inside(rest, names)
      {"..", []} -> nil
      {"..", [_ | names]} -> inside(rest, names)
      _ -> inside(rest, [name | names])
    end
  end

  defp anchor([]), do: ""
  defp anchor([fragment]), do: "#" <> encoded(fragment)

  # It may have some characters percent-encoded already.
  defp encoded(text), do: URI.encode(text, &(&1 == ?% or URI.char_unescaped?(&1)))
end
