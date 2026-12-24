// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7114: a value that does not conform to a protocol is reported in an
//! override's signature, in a map shape, as the value of a method declared
//! `-> P1 & P2`, and as the argument of an Erlang call whose parameter is a
//! union.

use super::super::native_types::load_native_declarations;
use super::bt7111_package_protocol_conformance::{
    assert_marked_lines, assert_marked_lines_reported, diags_beside, diags_with_natives,
};
use super::common::*;

const ENGINE: &str = "Protocol define: Engine\n  start: n :: Integer -> Integer\n";
const NAMED: &str = "Protocol define: Named\n  name -> String\n";
const GOOD: &str = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n  \
                    name -> String => \"good\"\n";
const BAD: &str = "Value subclass: Bad\n  name -> String => \"bad\"\n";
const OTHERS: [&str; 4] = [ENGINE, NAMED, GOOD, BAD];

/// `source` reports exactly its marked lines, each naming `start:`, whether the
/// protocols are another file's (as `build` and as the language server hand
/// them in) or the same file's.
#[track_caller]
fn assert_reports_missing_start(source: &str) {
    for protocol_entries in [false, true] {
        let diags = diags_beside(&OTHERS, source, protocol_entries);
        assert_marked_lines_reported(source, &diags);
    }
    let same_file = format!("{}{source}", OTHERS.concat());
    assert_marked_lines_reported(&same_file, &diags_beside(&[], &same_file, false));
}

/// An override may take more than its parent, never less: a protocol takes
/// every conforming class.
#[test]
fn an_override_parameter_may_widen_to_a_protocol_its_parents_type_conforms_to() {
    assert_reports_missing_start(
        "Object subclass: Base\n  \
           viaGood: g :: Good => g\n  \
           viaBad: g :: Bad => g\n  \
           viaNil: g :: Bad | Nil => g\n  \
           class viaBad: g :: Bad => g\n\
         Base subclass: Sub\n  \
           viaGood: g :: Engine => g\n  \
           viaBad: g :: Engine => g // reported\n  \
           viaNil: g :: Engine | Nil => g // reported\n  \
           class viaBad: g :: Engine => g // reported\n",
    );
}

/// An override may answer less than its parent, never more: a class may stand
/// for a protocol it conforms to.
#[test]
fn an_override_return_may_narrow_to_a_class_that_conforms() {
    assert_reports_missing_start(
        "type Motor = Engine\n\
         Object subclass: Base\n  \
           a: x -> Engine => x\n  \
           b: x -> Engine => x\n  \
           c: x -> Engine | Nil => x\n  \
           d: x -> Engine & Named => x\n  \
           e: x -> Engine & Named => x\n  \
           f: x -> Motor => x\n  \
           g: x -> List(Engine) => x\n  \
           h: x -> Engine | Nil => x\n  \
           class a: x -> Engine => x\n\
         Base subclass: Sub\n  \
           a: x -> Good => x\n  \
           b: x -> Bad => x // reported\n  \
           c: x -> Bad | Nil => x // reported\n  \
           d: x -> Good => x\n  \
           e: x -> Bad => x // reported\n  \
           f: x -> Bad => x // reported\n  \
           g: x -> List(Good) => x\n  \
           h: x -> Nil => x\n  \
           class a: x -> Bad => x // reported\n",
    );
}

/// The other direction of each: no conformer is provably the one class, and a
/// class takes less than the protocol.
#[test]
fn an_override_may_not_swap_a_class_and_its_protocol_the_wrong_way() {
    let source = "Object subclass: Base\n  \
                    take: g :: Engine => g\n  \
                    make: x -> Good => x\n\
                  Base subclass: Sub\n  \
                    take: g :: Good => g // reported\n  \
                    make: x -> Engine => x // reported\n";
    for protocol_entries in [false, true] {
        let diags = diags_beside(&OTHERS, source, protocol_entries);
        assert_marked_lines(source, &diags);
    }
}

#[test]
fn the_value_of_a_map_shapes_key_is_judged_by_conformance() {
    assert_reports_missing_start(
        "type Conf = #{#engine => Engine}\n\
         type Both = #{#engine => Engine & Named}\n\
         type Nested = #{#conf => Conf, ?#spare => Engine | Nil}\n\
         Value subclass: User\n  \
           t: c :: Conf => c\n  \
           both: c :: Both => c\n  \
           nested: c :: Nested => c\n  \
           ok => self t: #{#engine => Good new}\n  \
           no => self t: #{#engine => Bad new} // reported\n  \
           okBoth => self both: #{#engine => Good new}\n  \
           noBoth => self both: #{#engine => Bad new} // reported\n  \
           okNested => self nested: #{#conf => #{#engine => Good new}, #spare => nil}\n  \
           noNested => self nested: #{#conf => #{#engine => Bad new}} // reported\n  \
           noSpare => self nested: #{#conf => #{#engine => Good new}, #spare => Bad new} // reported\n  \
           okResult -> Conf => #{#engine => Good new}\n  \
           noResult -> Conf => #{#engine => Bad new} // reported\n  \
           local =>\n    \
             c :: Conf := #{#engine => Bad new} // reported\n    \
             c\n",
    );
}

#[test]
fn a_method_declared_to_return_an_intersection_is_checked() {
    assert_reports_missing_start(
        "typed Value subclass: User\n  \
           ok -> Engine & Named => Good new\n  \
           no -> Engine & Named => Bad new // reported\n  \
           nilable -> (Engine & Named) | Nil => Bad new // reported\n  \
           okNil -> (Engine & Named) | Nil => nil\n  \
           passed: p :: Engine & Named -> Engine & Named => p\n  \
           branch: b :: Boolean -> Engine & Named =>\n    \
             b ifTrue: [^Bad new] // reported\n    \
             Good new\n  \
           either: b :: Boolean -> Engine & Named => b ifTrue: [Good new] ifFalse: [Bad new] // reported\n",
    );
}

/// A parameter of a typed Erlang call that is a union is judged as a union, of
/// protocols and of classes alike.
#[test]
fn an_argument_for_a_union_parameter_of_an_erlang_call_is_checked() {
    let stub = parse_ok(
        "declare native: my_native\n  \
           drive: e :: Engine | Nil -> Integer\n  \
           count: n :: Integer | Nil -> Integer\n  \
           log: f :: True | False | Symbol -> Integer\n",
    );
    let judge = |source: &str, assert: &dyn Fn(&str, &[Diagnostic])| {
        for protocol_entries in [false, true] {
            let mut natives = NativeTypeRegistry::new();
            assert!(load_native_declarations(&stub.native_declarations, &mut natives).is_empty());
            let diags = diags_with_natives(&OTHERS, natives, source, protocol_entries);
            assert(source, &diags);
        }
    };
    judge(
        "Value subclass: User\n  \
           ok => Erlang my_native drive: Good new\n  \
           okNil => Erlang my_native drive: nil\n  \
           okUnion: g :: Good | Nil => Erlang my_native drive: g\n  \
           no => Erlang my_native drive: Bad new // reported\n  \
           noUnion: b :: Bad | Nil => Erlang my_native drive: b // reported\n",
        &|source, diags| assert_marked_lines_reported(source, diags),
    );
    judge(
        "Value subclass: User\n  \
           ok => Erlang my_native count: 1\n  \
           okNil => Erlang my_native count: nil\n  \
           no => Erlang my_native count: \"one\" // reported\n  \
           okFlag: b :: Boolean => Erlang my_native log: b\n  \
           noFlag: b :: Boolean => Erlang my_native count: b // reported\n",
        &|source, diags| assert_marked_lines(source, diags),
    );
}

/// `P1 & P2` compared with a symbol both admit holds that symbol where the
/// comparison is true, so a later misuse is reported.
#[test]
fn an_intersection_equal_to_a_symbol_is_that_symbol() {
    let shown = "Protocol define: Shown\n  asString -> String\n";
    let hashed = "Protocol define: Hashed\n  hash -> Integer\n";
    let source = "Value subclass: User\n  \
                    take: n :: Integer => n\n  \
                    held: p :: Shown & Hashed =>\n    \
                      (p =:= #foo) ifTrue: [self take: p] // reported\n";
    for protocol_entries in [false, true] {
        let diags = diags_beside(&[shown, hashed], source, protocol_entries);
        assert_marked_lines(source, &diags);
    }
}
