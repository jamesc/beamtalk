// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A declared type that does not fit its line wraps (BT-6668, BT-6748): a
//! return type moves below the last parameter, `->` leading it, two levels
//! in like a later keyword part; a type too long by itself breaks inside its
//! type arguments.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

/// `source` formats to `expected`, which is the same program and a fixed point
/// (so a break written by hand there is kept).
#[track_caller]
fn assert_formats(source: &str, expected: &str) {
    let out = format_source(source).expect("source formats");
    assert_eq!(out, expected);
    assert_eq!(format_source(&out).expect("output formats"), expected);
    assert_eq!(
        ast_fingerprint(&parse_source(source)),
        ast_fingerprint(&parse_source(&out))
    );
    assert!(out.lines().all(|l| l.chars().count() <= 100), "{out}");
}

#[test]
fn a_single_keyword_signature_breaks_before_the_arrow() {
    assert_formats(
        "Object subclass: C\n  onReload: callback :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object) =>\n    callback\n",
        "Object subclass: C\n\n  onReload: callback :: Block(ResolvedConfig, String, Object)\n      -> Block(ResolvedConfig, String, Object) =>\n    callback\n",
    );
}

#[test]
fn a_unary_signature_breaks_before_the_arrow() {
    assert_formats(
        "Object subclass: C\n  aVeryLongUnarySelectorNameThatGoesOnAndOnForeverAndEver -> Block(ResolvedConfig, String, Object) => nil\n",
        "Object subclass: C\n\n  aVeryLongUnarySelectorNameThatGoesOnAndOnForeverAndEver\n      -> Block(ResolvedConfig, String, Object) =>\n    nil\n",
    );
}

#[test]
fn a_standalone_method_signature_wraps() {
    assert_formats(
        "C >> onReload: callback :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object) => callback\n",
        "C >> onReload: callback :: Block(ResolvedConfig, String, Object)\n    -> Block(ResolvedConfig, String, Object) =>\n  callback\n",
    );
}

#[test]
fn a_protocol_signature_wraps() {
    assert_formats(
        "Protocol define: P\n  onReload: callback :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object)\n",
        "Protocol define: P\n  onReload: callback :: Block(ResolvedConfig, String, Object)\n      -> Block(ResolvedConfig, String, Object)\n",
    );
}

#[test]
fn a_parameter_type_too_long_by_itself_breaks_in_its_type_arguments() {
    assert_formats(
        "Object subclass: C\n  onReload: callback :: Block(ResolvedConfigurationWithALongName, StringWithALongName, ObjectWithALongName) -> Nil => nil\n",
        "Object subclass: C\n\n  onReload: callback :: Block(\n    ResolvedConfigurationWithALongName,\n    StringWithALongName,\n    ObjectWithALongName\n  ) -> Nil =>\n    nil\n",
    );
}

#[test]
fn a_return_type_too_long_on_its_own_line_breaks_in_its_type_arguments() {
    assert_formats(
        "Object subclass: C\n  reload -> Dictionary(ResolvedConfigurationWithALongName, Block(StringWithALongName, ObjectWithALongName)) => nil\n",
        "Object subclass: C\n\n  reload\n      -> Dictionary(\n        ResolvedConfigurationWithALongName,\n        Block(StringWithALongName, ObjectWithALongName)\n      ) =>\n    nil\n",
    );
}

#[test]
fn a_multi_keyword_signature_wraps_its_return_type_only_if_the_last_part_overflows() {
    assert_formats(
        "Object subclass: C\n  at: index :: Integer put: value :: Dictionary(KeyTypeName, ValueTypeName) ifAbsent: b :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object) => nil\n",
        "Object subclass: C\n\n  at: index :: Integer\n      put: value :: Dictionary(KeyTypeName, ValueTypeName)\n      ifAbsent: b :: Block(ResolvedConfig, String, Object)\n      -> Block(ResolvedConfig, String, Object) =>\n    nil\n",
    );
}

#[test]
fn a_state_type_breaks_in_its_type_arguments() {
    assert_formats(
        "Object subclass: C\n  state: handlers :: Dictionary(SomeVeryLongKeyTypeName, Block(ResolvedConfig, String, Object)) = #{}\n",
        "Object subclass: C\n  state: handlers :: Dictionary(\n    SomeVeryLongKeyTypeName,\n    Block(ResolvedConfig, String, Object)\n  ) = #{}\n",
    );
}

#[test]
fn a_local_annotation_breaks_in_its_type_arguments() {
    assert_formats(
        "Object subclass: C\n  m =>\n    handlersByNameAndByOtherThings :: Dictionary(SomeVeryLongKeyTypeName, Block(ResolvedConfig, String)) := self.u\n    handlersByNameAndByOtherThings\n",
        "Object subclass: C\n\n  m =>\n    handlersByNameAndByOtherThings :: Dictionary(\n      SomeVeryLongKeyTypeName,\n      Block(ResolvedConfig, String)\n    ) := self.u\n    handlersByNameAndByOtherThings\n",
    );
}

#[test]
fn a_signature_exactly_at_the_limit_stays_on_one_line() {
    let head = "  f: a :: Object -> ";
    let ty = "T".repeat(100 - head.len() - " =>".len());
    let source = format!("Object subclass: C\n\n{head}{ty} =>\n    a\n");
    assert_eq!(source.lines().nth(2).map(str::len), Some(100));
    assert_eq!(format_source(&source).expect("formats"), source);
}
