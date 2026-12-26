// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7149: the types of a `declare native:` stub name protocols and type
//! aliases, and mean what they mean in a method's signature. The stub is read
//! before either is known, so the checker resolves its types at the call.

use super::super::native_types::load_native_declarations;
use super::bt7111_package_protocol_conformance::{
    assert_marked_lines, assert_marked_lines_reported, diags_with_natives,
};
use super::common::*;

const ENGINE: &str = "Protocol define: Engine\n  start: n :: Integer -> Integer\n";
const NAMED: &str = "Protocol define: Named\n  name -> String\n";
const GOOD: &str = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n  \
                    name -> String => \"good\"\n";
const BAD: &str = "Value subclass: Bad\n  name -> String => \"bad\"\n";
const OTHERS: [&str; 4] = [ENGINE, NAMED, GOOD, BAD];

fn natives(stub: &str) -> NativeTypeRegistry {
    let mut natives = NativeTypeRegistry::new();
    let skipped = load_native_declarations(&parse_ok(stub).native_declarations, &mut natives);
    assert!(skipped.is_empty(), "{skipped:?}");
    natives
}

/// What `source` reports with `stub` in view, as `build` and as the language
/// server hand the protocols in.
fn judge(stub: &str, source: &str, assert: &dyn Fn(&str, &[Diagnostic])) {
    for protocol_entries in [false, true] {
        let diags = diags_with_natives(&OTHERS, natives(stub), source, protocol_entries);
        assert(source, &diags);
    }
}

#[test]
fn a_parameter_of_two_protocols_is_checked() {
    judge(
        "declare native: my_native\n  \
           drive: e :: Engine & Named -> Integer\n  \
           maybe: e :: (Engine & Named) | Nil -> Integer\n",
        "Value subclass: User\n  \
           ok => Erlang my_native drive: Good new\n  \
           no => Erlang my_native drive: Bad new // reported\n  \
           noUnion: x :: Good | Bad => Erlang my_native drive: x // reported\n  \
           okMaybe => Erlang my_native maybe: nil\n  \
           noMaybe => Erlang my_native maybe: Bad new // reported\n  \
           passed: x :: Engine & Named => Erlang my_native drive: x\n  \
           unknown: x => Erlang my_native drive: x\n",
        &assert_marked_lines_reported,
    );
    judge(
        "declare native: my_native\n  all: es :: List(Engine & Named) -> Integer\n",
        "Value subclass: User\n  \
           okAll: xs :: List(Good) => Erlang my_native all: xs\n  \
           noAll: xs :: List(Bad) => Erlang my_native all: xs // reported\n",
        &assert_marked_lines,
    );
}

#[test]
fn an_alias_is_what_it_stands_for() {
    judge(
        "declare native: my_native\n  \
           drive: e :: Motor -> Integer\n  \
           log: l :: Level -> Integer\n  \
           conf: c :: Conf -> Integer\n  \
           walk: t :: Tree -> Integer\n",
        "type Motor = Engine\n\
         type Level = #debug | #info\n\
         type Conf = #{#engine => Engine}\n\
         type Tree = Integer | List(Tree)\n\
         Value subclass: User\n  \
           okDrive => Erlang my_native drive: Good new\n  \
           noDrive => Erlang my_native drive: Bad new // reported\n  \
           okLog => Erlang my_native log: #info\n  \
           noLog => Erlang my_native log: #loud // reported\n  \
           okConf => Erlang my_native conf: #{#engine => Good new}\n  \
           noConf => Erlang my_native conf: #{#engine => Bad new} // reported\n  \
           notConf => Erlang my_native conf: 3 // reported\n  \
           okWalk => Erlang my_native walk: 3\n  \
           noWalk => Erlang my_native walk: \"leaf\" // reported\n",
        &assert_marked_lines,
    );
}

/// The result is typed too: a value of two protocols was `Never`, which
/// silences every later check, and an alias an unknown class.
#[test]
fn a_result_named_by_protocols_or_an_alias_is_typed() {
    judge(
        "declare native: my_native\n  \
           engine -> Engine & Named\n  \
           level -> Level\n",
        "type Level = #debug | #info\n\
         Value subclass: User\n  \
           take: n :: Integer => n\n  \
           name: s :: String => s\n  \
           okEngine => self name: (Erlang my_native engine) name\n  \
           noEngine => self take: (Erlang my_native engine) name // reported\n  \
           noLevel => self take: (Erlang my_native level) // reported\n",
        &assert_marked_lines,
    );
}

/// An alias used only through a stub is a dependency of the file, so that a
/// change to it checks the file again.
#[test]
fn an_alias_a_stub_names_is_a_dependency_of_the_caller() {
    let source = "type Level = #debug | #info\n\
                  Value subclass: User\n  \
                    log => Erlang my_native log: #info\n";
    let analysis = crate::semantic_analysis::analyse_full(
        &parse_ok(source),
        crate::semantic_analysis::AnalysisContext::default().with_native_type_registry(Some(
            std::sync::Arc::new(natives(
                "declare native: my_native\n  log: l :: Level -> Integer\n",
            )),
        )),
    );
    assert!(
        analysis
            .result
            .referenced_aliases
            .iter()
            .any(|alias| alias == "Level"),
        "{:?}",
        analysis.result.referenced_aliases
    );
}

/// Hover and the build's cache key read the signature, not the checker: both
/// must hold the types as written.
#[test]
fn the_signature_keeps_the_types_as_written() {
    let drive = |ty: &str| {
        natives(&format!(
            "declare native: my_native\n  drive: e :: {ty} -> {ty}\n"
        ))
    };
    let registry = drive("Engine & Named");
    let sig = registry.lookup("my_native", "drive", 1).expect("declared");
    assert_eq!(
        sig.display_signature(),
        "drive: e :: Engine & Named -> Engine & Named"
    );
    assert_ne!(
        registry.fingerprint(),
        drive("Engine & Other").fingerprint()
    );
}
