// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6355: three false positives the ADR 0161 phase 4 move onto `assignable`
//! raised in package code that built before it (`beamtalk-mint`,
//! `beamtalk-catalina`, `beamtalk-http`). Each test is the smallest shape of
//! the package code; the comment names the package.

use super::common::*;

/// `beamtalk-catalina`: `Socket upgrade: x options:` takes `Transport class`,
/// and the caller holds the transport as an `Object`. A value typed `Object`
/// (or `Behaviour`, or `Class`) can hold a class object, so the lenient rule
/// lets it through; an `Integer` cannot.
#[test]
fn an_object_value_may_be_the_class_object_a_metatype_parameter_asks_for() {
    let msgs = analyse_type_messages(
        "Object subclass: Transport\n  ping => 1\n\
         Object subclass: Probe\n  \
           take: t :: Transport class => t\n  \
           fromObject: o :: Object => self take: o\n  \
           fromBehaviour: b :: Behaviour => self take: b\n  \
           fromInteger: i :: Integer => self take: i\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(
        msgs[0].contains("expects Transport class, got Integer"),
        "got: {msgs:#?}"
    );
}

/// The three places D11 covers: the name of the place and the methods that
/// exercise it. `$V` is the type of the value, `$E` the one expected.
const D11_PLACES: [(&str, &str); 3] = [
    (
        "argument",
        "  take: t :: $E -> Object => t\n  probe: c :: $V -> Object => self take: c\n",
    ),
    ("return value", "  probe: c :: $V -> $E => c\n"),
    (
        "variable",
        "  probe: c :: $V -> Object =>\n    v :: $E := c\n    v\n",
    ),
];

fn d11_messages(place: &str, value: &str, expected: &str) -> Vec<String> {
    let methods = place.replace("$V", value).replace("$E", expected);
    analyse_type_messages(&format!(
        "Protocol define: Pingable\n  ping -> Integer\n\n\
         typed Object subclass: Probe\n{methods}"
    ))
}

/// BT-7447: `Class`, `Behaviour` and `Object` follow D11 as an argument, a
/// return value and an annotated variable, for `C class`, `P class` with a
/// protocol `P`, and either in a union.
#[test]
fn a_class_value_fits_a_metatype_as_an_argument_a_return_value_and_a_variable() {
    for (place, methods) in D11_PLACES {
        for value in ["Class", "Behaviour", "Object", "Behaviour & Pingable"] {
            for expected in [
                "Integer class",
                "Pingable class",
                "Integer class | Nil",
                "Pingable class | Nil",
            ] {
                let msgs = d11_messages(methods, value, expected);
                assert!(
                    msgs.is_empty(),
                    "{place}: {value} into {expected}, got: {msgs:#?}"
                );
            }
        }
    }
}

/// BT-7447: a type guard that rules out another class (`Object \ Integer`)
/// doesn't change that; a value that the guard makes an instance is refused.
#[test]
fn a_guarded_class_value_fits_a_metatype_in_the_same_places() {
    let guarded = |guard: &str| {
        D11_PLACES.map(|(place, methods)| {
            let guard = format!("=>\n    {guard}\n    ");
            let probe = methods.replace("=> self take: c", &format!("{guard}self take: c"));
            let probe = probe.replace("=> c\n", &format!("{guard}c\n"));
            let probe = probe.replace("=>\n    v ::", &format!("{guard}v ::"));
            assert_ne!(probe, methods, "{place}: no guard");
            (place, probe)
        })
    };
    for expected in ["Integer class", "Pingable class", "Integer class | Nil"] {
        for (place, methods) in guarded("(c isKindOf: Integer) ifTrue: [self error: \"no\"]") {
            let msgs = d11_messages(&methods, "Object", expected);
            assert!(msgs.is_empty(), "{place}: {expected}, got: {msgs:#?}");
        }
    }
    let [_, _, (_, variable)] = guarded("(c isKindOf: Integer) ifFalse: [self error: \"no\"]");
    let msgs = d11_messages(&variable, "Object", "Integer class");
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
}

/// BT-7447: an annotated variable still refuses a value that is no class
/// object, and a class object of another class.
#[test]
fn a_variable_typed_as_a_metatype_still_refuses_an_instance_and_another_class() {
    let (_, variable) = D11_PLACES[2];
    for (value, expected) in [
        ("Integer", "Integer class"),
        ("Integer", "Pingable class"),
        ("Integer", "Integer class | Nil"),
        ("String class", "Integer class"),
        ("String class", "Pingable class"),
    ] {
        let msgs = d11_messages(variable, value, expected);
        assert_eq!(msgs.len(), 1, "{value} into {expected}, got: {msgs:#?}");
    }
}

/// `beamtalk-http`: `merged :: RequestOptions := defaults merge: opts`. The
/// annotated local is the narrowing cast (ADR 0147 § `Dictionary` to shape),
/// and `defaults` is a map literal whose value type is the union of what the
/// literal held, so a shape with other value types (`String`, `Integer |
/// #unlimited`) is not rejected through it, neither as `merge:`'s argument nor
/// at the cast.
#[test]
fn a_map_literal_merged_with_a_shape_is_cast_by_an_annotated_local() {
    let msgs = analyse_type_messages(
        "type Opts = #{\n  ?#headers => List(List(String)),\n  ?#body => String,\n  \
           ?#timeout => Integer,\n  ?#max => Integer | #unlimited\n}\n\
         Value subclass: Probe\n  \
           field: hs :: List(List(String)) = #()\n  \
           field: to :: Integer = 30\n  \
           run: o :: Opts =>\n    \
             defaults := #{#headers => self.hs, #timeout => self.to}\n    \
             merged :: Opts := defaults merge: o\n    \
             merged\n",
    );
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

/// A shape that does not fit a typed `Dictionary` with *plain* value types is
/// still a mismatch: only a union in the expected slot is left unjudged.
#[test]
fn a_shape_with_the_wrong_plain_value_type_is_still_rejected() {
    let msgs = analyse_type_messages(
        "Value subclass: Probe\n  \
           take: d :: Dictionary(Symbol, Integer) => d\n  \
           run: s :: #{#a => String} => self take: s\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
}

fn registry_with_option_list() -> NativeTypeRegistry {
    let mut reg = NativeTypeRegistry::new();
    reg.register_module(
        "net",
        vec![FunctionSignature {
            name: "connect".to_string(),
            arity: 1,
            params: vec![ParamType {
                keyword: Some(ecow::EcoString::from("opts")),
                type_: InferredType::Known {
                    class_name: "List".into(),
                    type_args: vec![InferredType::simple_union(&["Symbol", "Integer"])],
                    provenance: TypeProvenance::Extracted,
                },
            }],
            return_type: InferredType::known("Integer"),
            provenance: TypeProvenance::Extracted,
            line: None,
            declared: None,
        }],
    );
    reg
}

fn ffi_messages(source: &str) -> Vec<String> {
    let module = parse_source(source);
    let hierarchy = ClassHierarchy::with_builtins();
    let mut checker = check_with_registry(&module, &hierarchy, registry_with_option_list());
    checker
        .take_diagnostics()
        .into_iter()
        .map(|d| d.message.to_string())
        .collect()
}

/// `beamtalk-mint`: `(Erlang gen_tcp) connect: ... opts: opts` with
/// `opts :: List(Object)`. A spec's option type is a union of tuples the
/// caller cannot name exactly, so a union in the spec's type argument is
/// judged by its class (`List`) alone.
#[test]
fn an_ffi_parameter_whose_type_argument_is_a_spec_union_is_judged_by_its_class() {
    let msgs = ffi_messages(
        "typed Object subclass: Probe\n  \
           go: opts :: List(Object) -> Integer =>\n    \
             (Erlang net) connect: opts\n",
    );
    assert!(
        !msgs.iter().any(|m| m.contains("net:connect")),
        "got: {msgs:#?}"
    );
}

/// The same parameter still rejects a non-list, and its message names the type
/// arguments (`expects List, got List` said nothing).
#[test]
fn an_ffi_argument_mismatch_shows_the_type_arguments() {
    let msgs = ffi_messages(
        "typed Object subclass: Probe\n  \
           go: opts :: Array(Integer) -> Integer =>\n    \
             (Erlang net) connect: opts\n",
    );
    let message = msgs
        .iter()
        .find(|m| m.contains("net:connect/1"))
        .unwrap_or_else(|| panic!("no FFI diagnostic in {msgs:#?}"));
    assert!(
        message.contains("expects List(Symbol | Integer), got Array(Integer)"),
        "got: {message}"
    );
}

/// The union in a spec's type argument is gradual in a union *argument* too,
/// not only for a plain `List(Object)` argument (BT-6355 review).
#[test]
fn an_ffi_union_argument_is_judged_like_its_members() {
    let msgs = ffi_messages(
        "typed Object subclass: Probe\n  \
           go: opts :: List(Object) | List(Integer) -> Integer =>\n    \
             (Erlang net) connect: opts\n",
    );
    assert!(
        !msgs.iter().any(|m| m.contains("net:connect")),
        "got: {msgs:#?}"
    );
}

/// Only the union slot is gradual: the other slots of the same parameter are
/// still compared (a `Dictionary`'s key slot next to a union value slot).
#[test]
fn a_union_slot_is_gradual_but_its_neighbours_are_judged() {
    let msgs = analyse_type_messages(
        "Value subclass: Probe\n  \
           take: d :: Dictionary(Integer, Integer | Nil) => d\n  \
           ok: s :: #{#a => Integer} => self take: s\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
}

/// The scope of the shape leniency, pinned: a *declared* `Dictionary(Symbol,
/// Integer | Nil)` parameter does not judge a shape's value types either (the
/// union slot is gradual wherever a shape meets a typed `Dictionary`), while a
/// plain value slot still does.
#[test]
fn the_shape_union_slot_leniency_covers_a_declared_dictionary_parameter() {
    let msgs = analyse_type_messages(
        "Value subclass: Probe\n  \
           take: d :: Dictionary(Symbol, Integer | Nil) => d\n  \
           lenient: s :: #{#a => String} => self take: s\n  \
           plain: d :: Dictionary(Symbol, Integer) => d\n  \
           strict: s :: #{#a => String} => self plain: s\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("plain:"), "got: {msgs:#?}");
}

/// The shape leniency stops at a typed `Dictionary`: a `Tuple` with a shape in
/// one slot still judges its union slot (BT-6355 review).
#[test]
fn a_tuple_with_a_shape_slot_still_judges_its_union_slot() {
    let msgs = analyse_type_messages(
        "Value subclass: Probe\n  \
           take: t :: Tuple(#{#a => Integer}, Integer | Nil) => t\n  \
           bad: t :: Tuple(#{#a => Integer}, String) => self take: t\n  \
           good: t :: Tuple(#{#a => Integer}, Integer) => self take: t\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("take:"), "got: {msgs:#?}");
}

/// BT-6319 review: a parameter typed with a *generic* protocol (`Pair(Integer)`)
/// is conformance-checked as the protocol `Pair`, as a plain protocol
/// parameter is. The text-based path rendered it `Pair(Integer)`, which names
/// no protocol, so it was never checked.
#[test]
fn a_generic_protocol_parameter_is_conformance_checked() {
    let msgs = analyse_type_messages(
        "Protocol define: Pair(T)\n  first -> T\n\n\
         Object subclass: Good\n  first => 1\n\n\
         Object subclass: Bad\n  other => 1\n\n\
         Object subclass: Probe\n  \
           take: p :: Pair(Integer) => p\n  \
           ok => self take: Good new\n  \
           bad => self take: Bad new\n",
    );
    let conformance: Vec<_> = msgs.iter().filter(|m| m.contains("conform")).collect();
    assert_eq!(conformance.len(), 1, "got: {msgs:#?}");
    assert!(
        conformance[0].contains("Bad does not conform to protocol Pair"),
        "got: {msgs:#?}"
    );
}
