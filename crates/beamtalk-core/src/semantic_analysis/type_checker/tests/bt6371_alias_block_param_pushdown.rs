// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6371: a method's block parameter typed with an alias (or a `Block(...)`
//! whose type arguments are aliases) must expand before the call site's block
//! literal parameters are inferred, so `[:x | x + 1]` is typed like it is for
//! the spelled-out `Block(Integer, Integer)`.

use super::common::*;

fn unannotated(source: &str) -> Vec<String> {
    analyse_diags(source)
        .iter()
        .filter(|d| d.message.contains("unannotated parameter"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn direct_block_type_is_clean() {
    let src = r"
type Step = Block(Integer, Integer)

typed Object subclass: Walker
  class direct: n :: Integer do: aBlock :: Block(Integer, Integer) -> Integer =>
    aBlock value: n

  class callDirect -> Integer =>
    self direct: 3 do: [:x | x + 1]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

#[test]
fn alias_of_block_type_infers_block_params() {
    let src = r"
type Step = Block(Integer, Integer)

typed Object subclass: Walker
  class viaAlias: n :: Integer do: aBlock :: Step -> Integer =>
    aBlock value: n

  class callViaAlias -> Integer =>
    self viaAlias: 3 do: [:x | x + 1]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

#[test]
fn alias_as_block_type_argument_infers_block_params() {
    let src = r"
type Rows = List(Integer)

typed Object subclass: Walker2
  class viaArgAlias: rows :: Rows do: aBlock :: Block(Rows, Integer, Rows) -> Rows =>
    aBlock value: rows value: 1

  class callViaArgAlias -> Rows =>
    self viaArgAlias: #(1, 2) do: [:acc :n | acc add: n]
";
    assert_eq!(unannotated(src), Vec::<String>::new());
}

#[test]
fn expansion_records_the_aliases_it_touched() {
    let src = r"
type Step = Block(Integer, Integer)
type Rows = List(Integer)

typed Object subclass: Walker
  class viaAlias: n :: Integer do: aBlock :: Step -> Integer =>
    aBlock value: n

  class viaArg: rows :: Integer do: aBlock :: Block(Rows, Integer) -> Integer =>
    aBlock value: #()

  class a -> Integer =>
    self viaAlias: 3 do: [:x | x + 1]

  class b -> Integer =>
    self viaArg: 3 do: [:r | r size]
";
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, _) = crate::source_analysis::parse(tokens);
    let got: Vec<String> = crate::semantic_analysis::analyse(&module)
        .referenced_aliases
        .iter()
        .map(ToString::to_string)
        .collect();
    assert!(got.contains(&"Step".to_string()), "got {got:?}");
    assert!(got.contains(&"Rows".to_string()), "got {got:?}");
}
