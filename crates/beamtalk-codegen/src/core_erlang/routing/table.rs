// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! GENERATED from
//! `runtime/apps/beamtalk_runtime/test/fixtures/tagged_map_routing_conformance.json`
//! by `routing_table_tests.rs` (BT-4292). Do not edit: change the fixture and
//! run `ROUTING_TABLE_BLESS=1 cargo test -p beamtalk-codegen --lib routing_table`.

use super::{Guard, PrivateKeys, PrivateValue, Representation, ReservedTupleTag, RoutingRow};

#[rustfmt::skip]
pub(super) static ROUTING_ROWS: &[RoutingRow] = &[
    RoutingRow { class: "Integer", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_integer")), target_module: Some("bt@stdlib@integer"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Float", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_float")), target_module: Some("bt@stdlib@float"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Character", aliases: &[], representation: Representation::RawTerm, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("a Character is an integer at run time: the dynamic path routes it to Integer, and Character-typed codegen already claims Character receivers") },
    RoutingRow { class: "String", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::StringTag), target_module: Some("bt@stdlib@string"), special_selectors: &["asBase64", "asBase64Url", "asBase64UrlUnpadded", "asHex", "asJson", "asStringLossy", "asStringUnchecked", "bitSize", "byteAt:", "concat:", "part:size:", "toBytes"], dynamic_only: None },
    RoutingRow { class: "Binary", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::BinaryOrStringTag), target_module: Some("bt@stdlib@binary"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Bitstring", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::UnalignedBitstring), target_module: Some("bt@stdlib@bitstring"), special_selectors: &[], dynamic_only: Some("send_bitstring/3 re-raises a Bitstring does_not_understand with a bit-size hint that bt@stdlib@bitstring:dispatch/3 does not add") },
    RoutingRow { class: "Symbol", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Symbol), target_module: Some("bt@stdlib@symbol"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "True", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::ExactAtom("true")), target_module: Some("bt@stdlib@true"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "False", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::ExactAtom("false")), target_module: Some("bt@stdlib@false"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Boolean", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_boolean")), target_module: None, special_selectors: &[], dynamic_only: Some("true and false dispatch to different modules (True, False)") },
    RoutingRow { class: "UndefinedObject", aliases: &["Nil"], representation: Representation::RawTerm, guard: Some(Guard::ExactAtom("nil")), target_module: Some("bt@stdlib@undefined_object"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Block", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_function")), target_module: Some("bt@stdlib@block"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Tuple", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::UnreservedTuple), target_module: Some("bt@stdlib@tuple"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "List", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_list")), target_module: Some("bt@stdlib@list"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Pid", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_pid")), target_module: Some("bt@stdlib@pid"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Port", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_port")), target_module: Some("bt@stdlib@port"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Reference", aliases: &[], representation: Representation::RawTerm, guard: Some(Guard::Bif("is_reference")), target_module: Some("bt@stdlib@reference"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "ZlibStream", aliases: &[], representation: Representation::RawTerm, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("a zlib:zstream() is a plain reference at run time: the dynamic path routes it to Reference, and no class guard can tell a zstream from any other reference (BT-4717)") },
    RoutingRow { class: "EtsTid", aliases: &[], representation: Representation::RawTerm, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("an ets:tid() is a plain reference at run time: the dynamic path routes it to Reference, and no class guard can tell a tid from any other reference (BT-4717)") },
    RoutingRow { class: "IoDevice", aliases: &[], representation: Representation::RawTerm, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("a file:io_device() is a file-server pid or a #file_descriptor{} record at run time: the dynamic path routes it by that representation, and no single class guard covers both (BT-4717)") },
    RoutingRow { class: "Dictionary", aliases: &[], representation: Representation::UntaggedMap, guard: Some(Guard::UntaggedMap), target_module: Some("bt@stdlib@dictionary"), special_selectors: &[], dynamic_only: None },
    RoutingRow { class: "Class", aliases: &[], representation: Representation::Record, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("a class object is a {'$beamtalk_class', Name} tuple answered by the class of that name") },
    RoutingRow { class: "Metaclass", aliases: &[], representation: Representation::Record, guard: None, target_module: None, special_selectors: &[], dynamic_only: Some("a metaclass object is a {'$beamtalk_metaclass', Name} tuple dispatched through the Metaclass chain") },
    RoutingRow { class: "ErlangModule", aliases: &[], representation: Representation::ProxyRouted, guard: None, target_module: Some("beamtalk_erlang_proxy"), special_selectors: &[], dynamic_only: Some("the native proxy is reached through a tagged map whose tag a class-tag guard would have to name; no typed send targets it") },
    RoutingRow { class: "Supervisor", aliases: &[], representation: Representation::SupervisorTuple, guard: None, target_module: None, special_selectors: &["isAlive", "stop"], dynamic_only: Some("a supervisor handle is dispatched by a hierarchy walk in the caller (ADR 0059), not by a module's dispatch/3") },
    RoutingRow { class: "DynamicSupervisor", aliases: &[], representation: Representation::SupervisorTuple, guard: None, target_module: None, special_selectors: &["isAlive", "stop"], dynamic_only: Some("a supervisor handle is dispatched by a hierarchy walk in the caller (ADR 0059), not by a module's dispatch/3") },
];

#[rustfmt::skip]
pub(super) static RESERVED_TUPLE_TAGS: &[ReservedTupleTag] = &[
    ReservedTupleTag { tag: "beamtalk_string", size: 2 },
    ReservedTupleTag { tag: "beamtalk_object", size: 4 },
    ReservedTupleTag { tag: "$beamtalk_class", size: 2 },
    ReservedTupleTag { tag: "$beamtalk_metaclass", size: 2 },
    ReservedTupleTag { tag: "beamtalk_supervisor", size: 4 },
];

#[rustfmt::skip]
pub(super) static PRIVATE_KEYS: &[PrivateKeys] = &[
    PrivateKeys { class: "Array", private: &["data"], declared: &[] },
    PrivateKeys { class: "Set", private: &["elements"], declared: &[] },
    PrivateKeys { class: "Bag", private: &["counts"], declared: &[] },
    PrivateKeys { class: "AnnouncementNavigation", private: &["announcer"], declared: &[] },
    PrivateKeys { class: "Arbitrary", private: &["description"], declared: &[] },
    PrivateKeys { class: "AtomicCounter", private: &["name", "ref", "table"], declared: &[] },
    PrivateKeys { class: "BindingsView", private: &["id", "pid", "scope"], declared: &[] },
    PrivateKeys { class: "ChangeEntry", private: &["files", "flushed"], declared: &["active", "authorKind", "className", "clean", "diff", "flushable", "intent", "kind", "loggedAt", "oldClass", "oldSelector", "orphan", "priorEpoch", "selector", "seq", "shadowed", "side", "sourceFile", "turn"] },
    PrivateKeys { class: "CompiledMethod", private: &["__defining_class__", "__doc__", "__method_info__", "__selector__", "__side__", "__signature__", "__source__"], declared: &[] },
    PrivateKeys { class: "DateTime", private: &["day", "hour", "millisecond", "minute", "month", "offsetMinutes", "second", "year"], declared: &[] },
    PrivateKeys { class: "Duration", private: &["millis"], declared: &[] },
    PrivateKeys { class: "ErlangModule", private: &["module"], declared: &[] },
    PrivateKeys { class: "Ets", private: &["table"], declared: &[] },
    PrivateKeys { class: "FileHandle", private: &["cursor", "fd", "mode", "path", "state"], declared: &[] },
    PrivateKeys { class: "Inspector", private: &["available", "kind", "node", "page", "parent", "path", "pid", "provenance", "subject"], declared: &[] },
    PrivateKeys { class: "PendingCall", private: &["asked", "class", "name", "owner", "receiver", "request", "selector"], declared: &[] },
    PrivateKeys { class: "Queue", private: &["queue"], declared: &[] },
    PrivateKeys { class: "Random", private: &["state"], declared: &[] },
    PrivateKeys { class: "Regex", private: &["compiled", "source"], declared: &[] },
    PrivateKeys { class: "ReplyTo", private: &["answered", "from"], declared: &[] },
    PrivateKeys { class: "Session", private: &["id", "meta", "pid"], declared: &[] },
    PrivateKeys { class: "StackFrame", private: &["arity", "class_name", "file", "function", "line", "module", "package", "visible"], declared: &[] },
    PrivateKeys { class: "Stream", private: &["description", "finalizer", "generator", "peek_key"], declared: &[] },
    PrivateKeys { class: "Subscription", private: &["ref"], declared: &[] },
    PrivateKeys { class: "SupervisionNode", private: &["parent_pid", "restartIntensity", "siblings", "strategy", "truncated"], declared: &["behaviourClass", "childCount", "kind", "node", "pid", "registeredName"] },
    PrivateKeys { class: "SystemAnnouncer", private: &["ref"], declared: &[] },
    PrivateKeys { class: "TestResult", private: &["duration", "failed", "passed", "profile", "skipped", "tests", "total"], declared: &[] },
    PrivateKeys { class: "Timer", private: &["actor", "later", "pid", "tref"], declared: &[] },
    PrivateKeys { class: "Uuid", private: &["bytes"], declared: &[] },
];

#[rustfmt::skip]
pub(super) static PRIVATE_VALUES: &[PrivateValue] = &[
    PrivateValue { key: "error", tag: "beamtalk_error", size: 7, private: &["erlang_class", "error", "raw_stacktrace"] },
    PrivateValue { key: "ref", tag: "beamtalk_announcer", size: 2, private: &["ref"] },
];

/// Selectors the dynamic entry point rewrites before classifying the receiver.
pub(super) static REWRITTEN_SELECTORS: &[&str] = &["perform:withArguments:timeout:"];

/// The root of the exception family, which the runtime routes to
/// `bt@stdlib@exception:dispatch` instead of the instance's own module.
pub(in crate::core_erlang) const EXCEPTION_ROOT_CLASS: &str = "Exception";
