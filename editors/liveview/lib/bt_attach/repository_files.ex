# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.RepositoryFiles do
  @moduledoc """
  Where the links of a package's README lead (BT-7474). `docs/guide.md` in it is a file of
  the package's repository, which isn't there offline, so the link leads to the file on the
  repository's page: at the commit that the package was built from if that is known, else at
  the newest one.

  A path counts from the package's directory in the repository, and one that begins with `/`
  from the top (BT-7514). A package whose build gives no directory is taken to be at the top.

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
          commit: String.t() | nil,
          directory: String.t() | nil
        }

  @doc """
  What the address of a link in the package's README leads to, or `nil` for nowhere.

  `fetched_from` is the page of the repository that `beamtalk.lock` names, and `commit` is one
  of that repository. So it says nothing if the package gives another as its own.
  `directory` is the package's in the repository at `address`.
  """
  @spec resolver(repository()) :: (String.t() -> String.t() | nil)
  def resolver(%{address: address, fetched_from: fetched_from, commit: commit} = repository) do
    page = if address && usable?(address), do: page(address)
    commit = if page && fetched_from && same?(page, page(fetched_from)), do: sha(commit)
    files = page && files(page, commit)
    directory = directory(repository.directory)
    &resolve(&1, page, files, directory)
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

  # The names of the directory, the last one first and encoded, as `inside/2` takes them.
  defp directory(path) when is_binary(path) and byte_size(path) <= @longest do
    names = String.split(path, "/")

    if String.valid?(path) and Enum.all?(names, &(&1 not in ["", ".", ".."])),
      do:
        names |> Enum.map(&URI.encode(&1, fn c -> URI.char_unreserved?(c) end)) |> Enum.reverse(),
      else: []
  end

  defp directory(_none), do: []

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

  defp resolve(address, page, files, directory) do
    cond do
      # A whole address. `DocFormat` makes a link of a web or mail address only.
      address =~ ~r/\A[a-z][a-z0-9+.-]*:/i -> address
      page == nil or address =~ ~r/\A\/\/|[\\\x00-\x1F\x7F]|%(?:2f|5c|0|1)/i -> nil
      true -> file(address, page, files, directory)
    end
  end

  defp file(address, page, files, directory) do
    [address | fragment] = String.split(address, "#", parts: 2)
    [path | _query] = String.split(address, "?", parts: 2)

    from = if String.starts_with?(path, "/"), do: [], else: directory

    case path |> String.split("/") |> inside(from) do
      nil -> nil
      _names when files == nil -> page
      # `#usage` is a place in the README itself.
      names when path == "" -> files <> joined(names ++ ["README.md"]) <> anchor(fragment)
      names -> files <> joined(names) <> anchor(fragment)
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

  defp joined(names), do: Enum.map_join(names, "/", &encoded/1)

  defp anchor([]), do: ""
  defp anchor([fragment]), do: "#" <> encoded(fragment)

  # It may have some characters percent-encoded already.
  defp encoded(text), do: URI.encode(text, &(&1 == ?% or URI.char_unescaped?(&1)))
end
