// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Built-in class definitions for the class hierarchy.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module defines the built-in classes (`ProtoObject`, `Object`, `Actor`,
//! `Integer`, `String`, etc.) that form the foundation of the Beamtalk type
//! hierarchy. These are registered before any user-defined classes.
//!
//! Most class definitions are auto-generated from `stdlib/src/*.bt` by `beamtalk build-stdlib`.
//! Only runtime-only classes without `.bt` source files (e.g., `Future`) are
//! defined manually here.
//!
//! `Future` has no source file by deliberate design, not by omission:
//! ADR 0043 makes actor message sends synchronous by
//! default, so ordinary Beamtalk code no longer receives a `Future` from a
//! message send, and `Parallel` (`stdlib/src/parallel.bt`) — not `Future` —
//! is the fan-out/join combinator surface (`all:`/`any:`), chosen specifically
//! to avoid reintroducing async/await "function coloring". `Future` survives
//! only as an FFI-only library (`beamtalk_future.erl`, BT-5909): no message
//! send, compiler intrinsic or dispatcher produces or understands a future,
//! and a raw pid answers no `await`/`whenResolved:` protocol. BEAM interop
//! code can still create one and call `beamtalk_future` directly. A real
//! `Future.bt` would add metadata without changing dispatch behavior. No
//! combinator ADR is planned.

use super::ClassInfo;
#[cfg(test)]
use super::MethodInfo;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use ecow::EcoString;
use std::collections::HashMap;

// Auto-generated stdlib class definitions from stdlib/src/*.bt
#[path = "generated_builtins.rs"]
mod generated;

/// Create a built-in method info (always primary, never sealed).
#[cfg(test)]
pub(super) fn builtin_method(selector: &str, arity: usize, defined_in: &str) -> MethodInfo {
    MethodInfo::synthesized(selector, defined_in, None, vec![None; arity], None)
}

/// Runtime-only built-in classes: no `stdlib/src/*.bt` source, so absent from
/// the generated set. The single source for this list: Rust checks below use
/// it, and `beamtalk build-stdlib` emits it into `beamtalk_generated_builtins.hrl`
/// as `?BEAMTALK_RUNTIME_ONLY_BUILTIN_CLASSES` for `beamtalk_class_metadata.erl`.
pub const RUNTIME_ONLY_BUILTIN_CLASSES: &[&str] = &["Future"];

/// Built-in classes whose instances are recognised by their Erlang term shape
/// at run time, not by a class tag a `native:` constructor writes (BT-4964).
///
/// `String` is a bare UTF-8 binary: `class_of` identifies it from the term
/// itself, so its methods are reachable on any string value even though its
/// parent `Binary` is `native: beamtalk_binary`. The "`new` answers the
/// parent's class" bug that makes a `Value`/`Object` subclass of a `native:`
/// class unusable cannot happen for it, so the native-subclass check
/// (`check_native_subclass_declares_native`) exempts exactly these classes,
/// and only while compiling the stdlib (`stdlib_mode`). Not derived from
/// `sealed` or any user-writable keyword; add a class here only when it is
/// identified by term shape.
pub const TERM_SHAPE_BUILTIN_CLASSES: &[&str] = &["String"];

/// Returns true if the given class name is a built-in class.
///
/// This is a fast O(1) check using a static set, suitable for hot paths
/// like `merge()`, `remove_classes()`, and project index filtering.
///
/// Includes both generated stdlib classes (from `stdlib/src/*.bt`) and runtime-only
/// built-ins like `Future`.
pub(super) fn is_builtin_class(name: &str) -> bool {
    // Runtime-only built-ins have no .bt source; all others (including Value)
    // are in the generated set.
    RUNTIME_ONLY_BUILTIN_CLASSES.contains(&name) || generated::is_generated_builtin_class(name)
}

/// Returns true if `name` is a built-in class identified by term shape (see
/// [`TERM_SHAPE_BUILTIN_CLASSES`]).
pub(super) fn is_term_shape_builtin_class(name: &str) -> bool {
    TERM_SHAPE_BUILTIN_CLASSES.contains(&name) && is_builtin_class(name)
}

/// Returns true if the given class name has runtime shadowing protection.
///
/// Includes both generated stdlib classes and runtime-only built-ins
/// (e.g., `Future`) that are protected from user shadowing.
///
/// Used by `check_stdlib_name_shadowing` to warn when user code tries to
/// define a class with a name that shadows a protected built-in.
pub(super) fn is_runtime_protected_class(name: &str) -> bool {
    // Runtime-only built-ins are not in the generated set; all other protected
    // classes (including Value) are covered by is_generated_builtin_class.
    RUNTIME_ONLY_BUILTIN_CLASSES.contains(&name) || generated::is_generated_builtin_class(name)
}

/// Returns true if `name` is a *generated* stdlib class — one with a real
/// `stdlib/src/*.bt` source file, parsed by `beamtalk build-stdlib`.
///
/// Unlike [`is_builtin_class`], this deliberately excludes `Future`: `Future`
/// has no `.bt` source and does not compile to a `bt@stdlib@{snake}`
/// module (ADR 0016), so it is not a "known stdlib type" in the sense
/// `beamtalk-codegen`'s `is_known_stdlib_type` needs (ADR 0119 step 0).
pub(super) fn is_generated_builtin_class(name: &str) -> bool {
    generated::is_generated_builtin_class(name)
}

/// Returns all built-in class definitions.
///
/// Combines auto-generated definitions from `stdlib/src/*.bt` with runtime-only
/// classes that have no source file (e.g., `Future`).
pub(super) fn builtin_classes() -> HashMap<EcoString, ClassInfo> {
    let mut classes = generated::generated_builtin_classes();

    // Future — runtime-only class (no stdlib/src/Future.bt source), by
    // deliberate design; see the module doc comment above.
    classes.insert(
        "Future".into(),
        ClassInfo {
            name: "Future".into(),
            // Runtime-only builtin (no .bt source): never synthesized.
            auto_ctors: None,
            superclass: Some("Object".into()),
            is_sealed: true,
            is_abstract: false,
            is_typed: false,
            is_internal: false,
            package: None,
            is_value: false,
            is_native: false,
            handle_scope: None,
            surface_incomplete: false,
            // Runtime-only: no `.bt` `new:` to inspect, so it runs in the constructor owner.
            in_caller_constructors: Vec::new(),
            // Runtime-only with no `.bt` module (native-backed): truthfully
            // module-less. Static dispatch excludes `Future` via the builtin
            // gate before reading this flag.
            is_module_less: true,
            state: vec![],
            state_types: HashMap::new(),
            state_has_default: HashMap::new(),
            state_kinds: HashMap::new(),
            initialize_assigns: std::collections::BTreeSet::new(),
            has_dynamic_field_writer: false,
            methods: vec![],
            class_methods: vec![],
            type_params: vec![],
            superclass_type_args: vec![],
        },
    );

    // Value is already present in the generated set (stdlib/src/value.bt).
    // Do NOT insert it manually here — that would silently overwrite generated
    // metadata (methods, state) if value.bt ever gains them (ADR 0042).

    classes
}

/// Returns every stdlib type alias (`type Name = ...`), reconstructed from
/// `generated_builtins.rs`'s persisted declaration-text table.
///
/// Mirrors [`builtin_classes`] immediately above — both are a bootstrap read
/// of data `beamtalk build-stdlib` snapshotted at the end of its *previous*
/// successful run, baked into this binary at compile time. Unlike
/// [`builtin_classes`], which stores each `ClassInfo` as a fully-materialised
/// Rust struct literal, each alias is stored as its exact `type Name = ...`
/// declaration source text (`generated::generated_stdlib_alias_sources`) and
/// reconstructed here via [`AliasRegistry::from_source_text`] — see that
/// generator's module doc (`build_stdlib.rs`) for the tradeoff behind that
/// choice. A string that fails to parse into an alias (should not happen for
/// generator-produced text, but defensive against a hand-edited or corrupted
/// file) is silently skipped rather than panicking.
///
/// Every returned entry has `package` set to `Some("stdlib")`, matching
/// `build_stdlib.rs`'s `generate_class_entry`, which hardcodes the same
/// `package: Some("stdlib".into())` for generated `ClassInfo` entries — the
/// whole generated table is, by construction, one package.
pub(super) fn stdlib_aliases() -> Vec<AliasInfo> {
    generated::generated_stdlib_alias_sources()
        .into_iter()
        .filter_map(AliasRegistry::from_source_text)
        .map(|mut info| {
            info.package = Some("stdlib".into());
            info
        })
        .collect()
}

/// `(path, source text)` of every stdlib file declaring a protocol —
/// `generated::generated_stdlib_protocol_files`, whose text is the stdlib
/// source itself (`include_str!`).
pub(super) fn stdlib_protocol_files() -> Vec<(&'static str, &'static str)> {
    generated::generated_stdlib_protocol_files()
}

#[cfg(test)]
mod tests {
    /// BT-6365: the checked-in generated metadata carries each class's own
    /// `internal` modifier, so E0401 fires for these classes from another package.
    #[test]
    fn generated_builtins_carry_internal_modifier() {
        let classes = super::generated::generated_builtin_classes();
        for name in ["XrefIndex", "MethodSourceScan"] {
            let info = classes
                .get(name)
                .unwrap_or_else(|| panic!("{name} missing"));
            assert!(info.is_internal, "{name} is declared internal");
            assert_eq!(info.package.as_deref(), Some("stdlib"));
        }
        let object = classes.get("Object").expect("Object");
        assert!(!object.is_internal, "a public stdlib class stays public");
    }

    #[test]
    fn builtin_set_includes_future() {
        assert!(super::is_builtin_class("Future"));
    }

    #[test]
    fn builtin_set_includes_value() {
        assert!(super::is_builtin_class("Value"));
    }

    #[test]
    fn builtin_set_includes_generated_classes() {
        assert!(super::is_builtin_class("Integer"));
        assert!(super::is_builtin_class("Object"));
        assert!(super::is_builtin_class("Array"));
    }

    #[test]
    fn builtin_set_excludes_user_classes() {
        assert!(!super::is_builtin_class("MyCustomClass"));
        assert!(!super::is_builtin_class("Person"));
    }

    #[test]
    fn protected_set_includes_runtime_only_classes() {
        assert!(super::is_runtime_protected_class("Future"));
        assert!(super::is_runtime_protected_class("Value"));
    }

    #[test]
    fn protected_set_includes_generated_classes() {
        assert!(super::is_runtime_protected_class("Integer"));
        assert!(super::is_runtime_protected_class("String"));
    }

    #[test]
    fn protected_set_excludes_user_classes() {
        assert!(!super::is_runtime_protected_class("MyCustomClass"));
    }

    #[test]
    fn builtin_classes_contains_future() {
        let classes = super::builtin_classes();
        assert!(
            classes.contains_key("Future"),
            "Future should be in builtin_classes()"
        );
    }

    #[test]
    fn builtin_classes_contains_value() {
        let classes = super::builtin_classes();
        assert!(
            classes.contains_key("Value"),
            "Value should be in builtin_classes()"
        );
    }

    #[test]
    fn future_is_sealed() {
        let classes = super::builtin_classes();
        let future = &classes["Future"];
        assert!(future.is_sealed, "Future should be marked as sealed");
    }

    #[test]
    fn value_is_not_sealed() {
        let classes = super::builtin_classes();
        let value = &classes["Value"];
        assert!(!value.is_sealed, "Value should not be sealed");
    }

    // ---- stdlib_aliases() ----

    #[test]
    fn stdlib_aliases_reconstructs_known_generated_entries() {
        // Every entry generated_builtins.rs currently carries should
        // reconstruct into a real AliasInfo with `package` stamped "stdlib" —
        // proves the generated-table round trip end to end (as opposed to
        // unit-testing `AliasRegistry::from_source_text` in isolation, which
        // `alias_registry.rs`'s own tests already do).
        let aliases = super::stdlib_aliases();
        assert!(
            !aliases.is_empty(),
            "expected at least one generated stdlib alias (e.g. SupervisionStrategy)"
        );
        for info in &aliases {
            assert_eq!(
                info.package.as_deref(),
                Some("stdlib"),
                "every generated stdlib alias should be stamped package \"stdlib\", got: {info:?}"
            );
        }
    }
}
