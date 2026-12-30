# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttachWeb.Live.SignatureTest do
  @moduledoc "BT-2606, BT-2625: which selector a method's source has."
  use ExUnit.Case, async: true

  alias BtAttachWeb.Live.Signature

  for {source, selector} <- [
        {"increment => self.value", "increment"},
        {"at: i put: v => nil", "at:put:"},
        {"at: i :: Integer put: v::String -> Nil => nil", "at:put:"},
        {"+ other => nil", "+"},
        {"-> value => nil", "->"},
        {"size -> Integer => 0", "size"},
        {"// one\n/// two\n\n  bar => 1", "bar"},
        # A modifier, unless it is the method's own name.
        {"class sealed make => 1", "make"},
        {"internal at: i => 1", "at:"},
        {"class => 1", "class"},
        {"sealed -> Boolean => true", "sealed"},
        {"sealed -> other => nil", "->"},
        # No signature yet.
        {"", ""},
        {"// a comment only", ""},
        {"increment", ""},
        {"increment\n  => 1", ""},
        {"class ->", ""},
        {"=> 1", ""},
        {"1 => nil", ""},
        {nil, ""}
      ] do
    test "#{inspect(source)} is #{inspect(selector)}" do
      assert Signature.selector(unquote(source)) == unquote(selector)
    end
  end
end
