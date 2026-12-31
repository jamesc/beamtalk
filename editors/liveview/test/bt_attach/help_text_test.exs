# Copyright 2026 James Casey
# SPDX-License-Identifier: Apache-2.0

defmodule BtAttach.HelpTextTest do
  use ExUnit.Case, async: true

  alias BtAttach.HelpText

  test "asks?/1 tells the code whose answer is help" do
    for code <- [
          "Beamtalk help: #Package selector: #classes:",
          "h := Beamtalk help: Counter.",
          "Beamtalk  erlangHelp: \"lists\""
        ],
        do: assert(HelpText.asks?(code), code)

    for code <- ["(Beamtalk help: Counter) size", "Beamtalk version", "Foo help: Counter"],
        do: refute(HelpText.asks?(code), code)
  end

  describe "to_markdown/1" do
    test "a method: its signature as code, and its comment as written" do
      text = """
      == Package >> classes: ==
      [internal] [sealed]
      (inherited from Object)
        classes: name :: String -> List(Symbol)

      Return a List.

      ## Examples
      ```beamtalk
      Package classes: "stdlib"
      ```\
      """

      assert HelpText.to_markdown(text) == """
             ## `Package >> classes:`

             [internal] [sealed] (inherited from Object)

             ~~~~~~~~ signatures
             classes: name :: String -> List(Symbol)
             ~~~~~~~~

             Return a List.

             ## Examples
             ```beamtalk
             Package classes: "stdlib"
             ```\
             """
    end

    test "`See also:` is the `@see` lines it was made of" do
      list = """
      See also:
        Actor - for (some) processes
        Actor class >> spawn
        Actor >> + - to add
        Actor, too
        docs/a.md >> b\
      """

      written = """
      @see Actor (for (some) processes)
      @see Actor class#spawn
      @see Actor#+ (to add)
      @see Actor, too
      @see docs/a.md >> b\
      """

      assert HelpText.to_markdown("== A >> b ==\n  b\n\nText.\n\n" <> list) =~
               ~r/\n\nText\.\n\n\Q#{written}\E\z/

      assert HelpText.to_markdown("== A ==\n#{list}\nInstance methods:\n  b") =~
               "\n\n#{written}\n\n### Instance methods\n"
    end

    test "a class: its comment, and its methods as code" do
      text = """
      == Counter < Actor ==
      [internal] [abstract]
      Counts.

      Instance methods:
        not a list of them

      Instance methods:
        === Reading ===
        value -> Integer
        (uncategorized)
        reset [sealed]
        reset: n [internal]
      Class methods:
        startingAt: n
      Inherited from Actor (2 methods): pid, stop
      Inherited class methods from Class (1 methods): name
      Use :help ClassName selector for method details, or Beamtalk help: ClassName selector: #method in code.\
      """

      assert HelpText.to_markdown(text) == """
             ## `Counter < Actor`

             [internal] [abstract]

             Counts.

             Instance methods:
               not a list of them

             ### Instance methods

             **Reading**

             ~~~~~~~~ signatures
             value -> Integer
             ~~~~~~~~

             (uncategorized)

             ~~~~~~~~ signatures
             reset [sealed]
             reset: n [internal]
             ~~~~~~~~

             ### Class methods

             ~~~~~~~~ signatures
             startingAt: n
             ~~~~~~~~

             Inherited from Actor (2 methods): `pid, stop`

             Inherited class methods from Class (1 methods): `name`

             Use `:help ClassName selector` for method details, or `Beamtalk help: ClassName selector: #method` in code.\
             """
    end

    test "an Erlang function: its specs as code, and its comment as written" do
      text = """
      lists:reverse
        Erlang: -spec reverse(List1) -> List2
                       when List1 :: [T].
        reverse: list1 :: List -> List

      Reverses `List1`.

      ## Examples
      """

      assert HelpText.to_markdown(text) == """
             ## `lists:reverse`

             ~~~~~~~~ signatures
             Erlang: -spec reverse(List1) -> List2
                            when List1 :: [T].
             reverse: list1 :: List -> List
             ~~~~~~~~

             Reverses `List1`.

             ## Examples\
             """
    end

    test "an Erlang module: its comment, and its functions as code" do
      text = """
      Erlang module: lists

      List processing.

      Functions:
        all: pred :: Block list: list :: List -> Boolean
        zip/2
      """

      assert HelpText.to_markdown(text) == """
             ## `lists`

             List processing.

             ### Functions

             ~~~~~~~~ signatures
             all: pred :: Block list: list :: List -> Boolean
             zip/2
             ~~~~~~~~\
             """
    end

    test "any other text keeps its lines" do
      text = "type Id = Integer | String\n\n  An id.\n\nDeclared in: REPL"
      assert HelpText.to_markdown(text) == "~~~~~~~~ text\n" <> text <> "\n~~~~~~~~"
    end
  end
end
