// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `__beamtalk_meta/0` construction (ADR 0068/0070/0098).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Static reflection metadata embedded directly in the compiled BEAM module:
//! class name, superclass, fields, instance/class method signatures
//! (including generic-type and toolchain-provenance encoding), and the
//! `BuilderState.meta` variant `generate_register_class` bakes into
//! `register_class/0` for use during `init/1` (before `__beamtalk_meta/0`
//! itself is callable — ADR 0050 Phase 5).
//!
//! Kind-agnostic: called for actor, value-type, and native-facade classes
//! alike — split out of `gen_server/methods.rs`, which was actor-specific
//! in name but carried this shared logic.

use super::CoreErlangGenerator;
use super::gen_server::extract_package_from_module_name;
use super::selector_mangler::safe_atom_name;
use super::value_accessors::{AutoSlotMethods, compute_auto_slot_methods};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::{Document, join, leaf};
use beamtalk_core::ast::{
    ClassDefinition, ClassKind, MethodDefinition, Module, SlotKind, StateDeclaration,
    TypeParamDecl, declared_shape_migrations,
};
use beamtalk_core::semantic_analysis::alias_registry::AliasRegistry;
use beamtalk_core::semantic_analysis::class_hierarchy::{ClassInfo, DeclaredType};

/// The runtime ABI a compiled module declares as `module_abi` in
/// `__beamtalk_meta/0`. The runtime's load gate
/// (`beamtalk_module_abi:check_class_info_abi/2`, enforced at class
/// registration, hot reload and the release preflight) refuses a module whose
/// value is not exactly `?BT_MODULE_ABI` in
/// `runtime/apps/beamtalk_runtime/include/beamtalk_module_abi.hrl`;
/// `module_abi_matches_the_runtime_header` keeps the two equal.
///
/// `1`-`3` were the class-variable calling conventions of ADR 0130, 0137 and
/// 0142, declared under an older key. ADR 0153 deleted the runtime modules
/// those conventions call, so the number moved to `4` under a new key and a
/// module built by an older compiler (no `module_abi`) is refused with a clear
/// message instead of failing with `undef`.
///
/// `5` is ADR 0156's single home for actor state. A compiled actor method
/// stores the `State` it is given to the actor-state cell on entry and answers
/// the cell on exit; no compiled code threads a state of its own. A module of
/// ABI `4` threads `State` and relies on the callee answering the state it
/// threaded: an old caller that passes `State` to a new callee, or a new
/// caller that reads the cell after an old callee, would see a cell that is
/// behind, silently. The gate refuses the older module at load instead.
///
/// `6` is ADR 0167's class object without a pid. A module of ABI `5` builds
/// `{'$beamtalk_class', Name, Pid}`, which no reader takes for a class any more,
/// and calls `beamtalk_class_shadow_flags:class_ref/1`, which is gone. The
/// delegate form of `beamtalk_erlang_proxy:ffi_call_raised` lost a slot that
/// only held `none` (BT-5770).
///
/// `7` is a class without a process (BT-6714). A module of ABI `6` asks
/// `erlang:whereis/1` for one in its `on:do:` filters, `isKindOf:` tests and
/// typed `class` sends, and would take every class for a missing one. BT-7119
/// changed what an actor's callbacks call and kept `7`: no release has `7`
/// yet, and a development build is rebuilt when the compiler changes.
///
/// `8` asks a guard module of each class that it knows something about before it
/// looks that up (BT-7120, `class_assumptions.rs`). A runtime of ABI `7` makes no
/// such modules.
///
/// `9` starts an actor through `beamtalk_actor_start:spawn_instance/4` (ADR 0170
/// §3, BT-7085), which a runtime of ABI `8` does not have, and compiles an
/// instance method `foo` of any class to the function `__method_foo` (BT-7074).
pub(super) const MODULE_ABI: i64 = 9;

/// ADR 0098 Phase 3: producing-toolchain identity baked into a module's
/// `__beamtalk_meta/0` map so a *loaded* module is self-describing — consumers
/// (workspace attach, tooling) can detect staleness without re-reading the
/// on-disk stamp.
///
/// Both values are compile-time literals supplied by the CLI
/// (`beam_compiler.rs`), never a runtime `erlang:system_info/1` call in the
/// generated module: the latter would bake the bare OTP release (`"27"`) rather
/// than the compound key the stamp uses (`"27-15.0.1"`). `None` (REPL, tests, or
/// an older toolchain) omits the key entirely.
#[derive(Clone, Copy, Default)]
pub(crate) struct MetaProvenance<'a> {
    /// The producing `BEAMTALK_VERSION`, verbatim.
    pub beamtalk_version: Option<&'a str>,
    /// The producing compound OTP version (`<release>-<erts>`).
    pub otp_release: Option<&'a str>,
    /// BT-3916: this class's instance-side methods that are provisions of a
    /// stdlib protocol (`uses: Enumerable`), emitted as `'stdlib_trait_methods'`
    /// (omitted when empty). The runtime's list-op receiver guard
    /// (`beamtalk_behaviour_intrinsics:selectorProviderFromName/2`) reads it to
    /// classify a flattened provision by its origin rather than its module.
    pub stdlib_trait_methods: &'a [String],
    /// this class's directly-callable constructors (`new` and/or
    /// `new:`), emitted as `'direct_constructors'` (omitted when empty).
    /// Dynamic `class_send` for these selectors builds in the caller via a
    /// direct module call instead of routing through the class's constructor owner.
    pub direct_constructors: &'a [String],
    /// BT-3916: the class defines, outside the stdlib, a collection message the
    /// stdlib's collection methods run through; emitted as
    /// `'overrides_collection_selector' => 'true'` (omitted when `false`).
    pub overrides_collection_selector: bool,
    /// BT-3951: the class defines, outside the stdlib, a message the stdlib's
    /// `Collection` provisions build their answer with (`species`, class-side
    /// `withAll:`); emitted as `'overrides_species_construction' => 'true'`
    /// (omitted when `false`). Read only for the species-dependent selectors.
    pub overrides_species_construction: bool,
    /// BT-4280: the class's compiled instance methods are cell-mode actor
    /// methods that store their `State` argument to the cell on entry and answer
    /// the cell (ADR 0156; `ClassHierarchy::threads_actor_state`); emitted as
    /// `'threads_actor_state' => 'true'` (omitted when `false`, which the
    /// runtime reads the same as a module compiled before the flag existed).
    /// `beamtalk_dispatch:inherited_target/2` reads it to let a subclass's
    /// `dispatch/4` default arm call this class's compiled method directly.
    pub threads_actor_state: bool,
    /// BT-4409: whether this class itself defines a class-side `new:` that is
    /// user code (`ClassHierarchy::defines_user_class_new1`); emitted as
    /// `'defines_user_class_new1' => 'true' | 'false'`, omitted when unknown
    /// (no hierarchy). The runtime publishes it per class; it says whose
    /// constructor the look-up of `new:` has found
    /// (`beamtalk_class_dispatch:constructor_answer/2`).
    pub defines_user_class_new1: Option<bool>,
    /// BT-4479: whether this class itself defines a class-side `new` that is
    /// user code (`ClassHierarchy::defines_user_class_new0`); emitted as
    /// `'defines_user_class_new0' => 'true' | 'false'`, omitted when unknown.
    /// The runtime reads it as it reads `defines_user_class_new1`.
    pub defines_user_class_new0: Option<bool>,
    /// This class's constructors that run in the caller
    /// (`ClassHierarchy::in_caller_constructors_of`), left out of its published
    /// `process_bound_class_selectors`.
    pub in_caller_constructors: &'a [ecow::EcoString],
    /// The unit's type aliases, to tell whether a field's declared type admits
    /// `nil` ([`CoreErlangGenerator::meta_required_fields_entry`]).
    pub aliases: Option<&'a AliasRegistry>,
}

/// Representation of a type in runtime meta (`method_info` `return_type` /
/// `param_types`, `field_types`, `superclass_type_args`).
///
/// ADR 0068: Generic classes emit `{type_param, Name, Index}` tagged tuples
/// for type parameters and `{generic, Base, [Params]}` for parameterised types,
/// rather than flat atom strings.
///
/// Every composite type is a tagged tuple, so no atom holds more than one name
/// and a type of any length fits Erlang's 255-character atom limit. The runtime
/// renders these terms back to type text (`beamtalk_meta_type:to_binary/1`);
/// `meta_type_conformance.json` pins both directions.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum MetaTypeRepr {
    /// No type annotation — rendered as `'none'`.
    None,
    /// A concrete named type — rendered as `'TypeName'`.
    Atom(String),
    /// A reference to a class-level type parameter — rendered as
    /// `{'type_param', 'Name', Index}`.
    TypeParam { name: String, index: i32 },
    /// A parameterised type — rendered as
    /// `{'generic', 'Base', [Param1, Param2, ...]}`.
    Generic {
        base: String,
        parameters: Vec<MetaTypeRepr>,
    },
    /// A union type — rendered as `{'union', [Member1, Member2, ...]}`.
    Union(Vec<MetaTypeRepr>),
    /// A singleton/literal type, e.g. `#north` — rendered as
    /// `{'singleton', 'north'}` (the name, without the leading `#`).
    Singleton(String),
    /// `Left & Right` — rendered as `{'intersection', Left, Right}`.
    Intersection(Box<MetaTypeRepr>, Box<MetaTypeRepr>),
    /// `Base \ Excluded` — rendered as `{'difference', Base, Excluded}`.
    Difference(Box<MetaTypeRepr>, Box<MetaTypeRepr>),
}

/// Tuple representing a method entry for `method_info` / `class_method_info` meta maps.
///
/// Fields: (`erlang_selector`, `arity`, `return_type`, `param_types`, `is_sealed`, `is_internal`)
pub(super) type MethodInfoEntry = (String, usize, MetaTypeRepr, Vec<MetaTypeRepr>, bool, bool);

impl CoreErlangGenerator {
    /// Generates the `__beamtalk_meta/0` function.
    ///
    /// Embeds static reflection metadata directly in the compiled BEAM module.
    /// This enables zero-process reflection queries for structural data:
    /// class name, superclass, fields, instance methods, and class methods.
    ///
    /// Dynamic classes created via `beamtalk_class_builder` do not have this function;
    /// the runtime falls back to `gen_server` calls when `erlang:function_exported/3` (BIF)
    /// returns false.
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// '__beamtalk_meta'/0 = fun () ->
    ///     ~{'class' => 'Counter',
    ///       'superclass' => 'Actor',
    ///       'fields' => ['value'],
    ///       'methods' => [{'increment', 0}, {'decrement', 0}, {'getValue', 0}],
    ///       'class_methods' => [{'new', 0}]
    ///     }~
    /// ```
    #[allow(clippy::unused_self)] // method on impl for API consistency
    pub(in crate::core_erlang) fn generate_meta_function(
        &self,
        module: &Module,
    ) -> Document<'static> {
        let Some(class) = module.classes.first() else {
            return Document::Nil;
        };

        // ADR 0070 Phase 4: Extract package name from BEAM module name (bt@{package}@{class})
        let package_name = extract_package_from_module_name(&self.module_name);

        docvec![
            "'__beamtalk_meta'/0 = fun () ->\n",
            "    ",
            // include_standalone: false — standalone methods are folded into the class (BT-4721), not static
            Self::build_meta_map_doc(
                class,
                module,
                false,
                package_name.as_deref(),
                self.meta_provenance(),
            ),
            "\n\n",
        ]
    }

    /// Builds the Core Erlang map document for the static class metadata.
    ///
    /// Used by both `generate_meta_function` (for `__beamtalk_meta/0`) and
    /// `generate_register_class` (for the `'meta'` key in `BuilderState`).
    ///
    /// ADR 0050 Phase 5: `erlang:function_exported/3` returns `false` during `on_load`,
    /// so `__beamtalk_meta/0` cannot be called from within the `on_load` callback chain.
    /// Including this map literal in `BuilderState` makes the data available during `init/1`.
    ///
    /// When `include_standalone` is `false` (used for `__beamtalk_meta/0`), standalone
    /// Tonel-style methods (`module.method_definitions`) are excluded — they are
    /// folded into the class (BT-4721) and deliberately absent from the static meta. When `true`
    /// (used for `BuilderState.meta`), standalone methods are included so that
    /// return-type information is available to `init/1` during `on_load`.
    pub(super) fn build_meta_map_doc(
        class: &ClassDefinition,
        module: &Module,
        include_standalone: bool,
        package_name: Option<&str>,
        provenance: MetaProvenance<'_>,
    ) -> Document<'static> {
        Self::build_meta_map_doc_with_extra(
            class,
            module,
            include_standalone,
            class
                .backing_module
                .as_ref()
                .map_or(Document::Nil, |backing| {
                    docvec![
                        Self::native_flag_entry(),
                        Self::native_module_entry(&backing.name),
                    ]
                }),
            package_name,
            provenance,
        )
    }

    /// BT-4930: the `'native' => 'true'` meta entry, read back by `decode.rs` so a
    /// compiled dependency's `ClassInfo` is native. Shared by the native facade
    /// and the standard builder; absent (not `'false'`) for non-native classes
    /// so their meta output is unchanged.
    pub(super) fn native_flag_entry() -> Document<'static> {
        docvec![
            ",\n      ",
            leaf::atom("native"),
            " => ",
            leaf::atom("true"),
        ]
    }

    /// The `'native_module'` meta entry of a `native:` class that is not an actor: the
    /// Erlang module its `self delegate` methods call (ADR 0101). Not
    /// `'backing_module'`, which a native actor's facade has instead and which the
    /// runtime takes for the module of the actor's process.
    fn native_module_entry(module: &str) -> Document<'static> {
        docvec![
            ",\n      ",
            leaf::atom("native_module"),
            " => ",
            leaf::atom(module.to_string()),
        ]
    }

    /// Like `build_meta_map_doc` but appends extra map entries before closing the map.
    ///
    /// Used by native facade codegen to add `'native'` and `'backing_module'` keys
    /// while reusing the standard meta map structure.
    #[allow(clippy::too_many_lines)] // one contiguous map literal; splitting hurts readability
    pub(super) fn build_meta_map_doc_with_extra(
        class: &ClassDefinition,
        module: &Module,
        include_standalone: bool,
        extra_entries: Document<'static>,
        package_name: Option<&str>,
        provenance: MetaProvenance<'_>,
    ) -> Document<'static> {
        let class_name = class.name.name.to_string();
        let superclass_name = class
            .superclass
            .as_ref()
            .map_or_else(|| "nil".to_string(), |s| s.name.to_string());

        // Build fields list from instance state declarations
        let fields: Vec<String> = class
            .state
            .iter()
            .map(|s| s.name.name.to_string())
            .collect();

        let fields_doc = Self::meta_atom_list(&fields);

        // Boolean flags
        let is_sealed_doc = Self::meta_bool(class.is_sealed);
        let is_abstract_doc = Self::meta_bool(class.is_abstract);
        let is_value_doc = Self::meta_bool(class.class_kind == ClassKind::Value);
        let is_typed_doc = Self::meta_bool(class.is_typed);
        let is_internal_doc = Self::meta_bool(class.is_internal);

        // ADR 0071 Phase 4: Emit class-level visibility
        let visibility_doc: Document<'static> = if class.is_internal {
            Document::Str("'internal'")
        } else {
            Document::Str("'public'")
        };

        // field_types: map of field name → declared type (`MetaTypeRepr`) or 'none'
        let field_types_doc = Self::meta_field_types_map(&class.state, &class.type_params);

        // field_has_default — map of field name → 'true' | 'false'.
        // Cross-file consumers use this to identify typed-no-default fields
        // without the AST (post-initialize validation in gen_server codegen).
        let field_has_default_doc = Self::meta_field_has_default_map(&class.state);

        // field_kinds (ADR 0124 §1): map of field name → 'eager' | 'late'.
        // The guarded read (B3) and cross-file `ClassInfo` population
        // (`beamtalk-compiler-port`'s `parse_class_info_from_meta_term`) read
        // it so an inherited or cross-file `late` slot is known without the
        // declaring class's AST. ADR 0153: there are no class variables, so
        // the class-side `class_fields`/`class_field_kinds` keys are gone; the
        // runtime reads a missing key as empty.
        let field_kinds_doc = Self::meta_field_kinds_map(&class.state);

        // initialize_assigns (ADR 0124 A2a): this class's own `initialize`
        // definitely-assigned slot summary — a must-analysis
        // (`beamtalk-core`'s `analyze_initialize_assigns`), not the flattened
        // chain (that composition happens on read, via `ClassHierarchy::
        // all_initialize_assigns`). Empty when
        // the class declares no `initialize`.
        let initialize_assigns_doc = Self::meta_initialize_assigns_list(class);

        // Compute auto-slot methods once and share across method_info / class_method_info
        let auto = compute_auto_slot_methods(class);
        let method_info_doc = Self::meta_method_info_map(&Self::meta_instance_method_entries(
            class,
            module,
            auto.as_ref(),
            include_standalone,
        ));
        let class_method_info_doc = Self::meta_method_info_map(&Self::meta_class_method_entries(
            class,
            module,
            auto.as_ref(),
            include_standalone,
        ));

        // ADR 0068: Emit type_params list for generic classes
        let type_params_doc = Self::meta_atom_list(
            &class
                .type_params
                .iter()
                .map(|tp| tp.name.name.to_string())
                .collect::<Vec<_>>(),
        );

        // BT-6368: emit the type arguments applied to the superclass
        // (`Box(Small) subclass: B` -> `[Small]`) as `MetaTypeRepr`s, so a
        // class hierarchy rebuilt from BEAM metadata keeps the mapping.
        let superclass_type_args_doc = Self::meta_type_repr_list_doc(
            &class
                .superclass_type_args
                .iter()
                .map(|ta| Self::type_annotation_to_meta_repr(ta, &class.type_params))
                .collect::<Vec<_>>(),
        );

        // ADR 0127 §10a / BT-3593: emit this class's `uses:` protocol names
        // (declaration order) so `beamtalk_object_class:init/1` can populate
        // `beamtalk_protocol_registry`'s users index (`register_uses/2`) —
        // that call site previously read this key from `Meta`/`ClassInfo`
        // as a documented no-op ("codegen does not bake `uses` into
        // `__beamtalk_meta`/`ClassInfo` yet"); this is the wiring it was
        // left waiting for. A class with no `uses:` lines emits `[]`,
        // matching `register_uses/2`'s own "no entries" contract.
        let uses_doc = Self::meta_atom_list(
            &class
                .uses
                .iter()
                .map(|u| u.protocol.name.to_string())
                .collect::<Vec<_>>(),
        );

        // ADR 0070 Phase 4: Emit package name as compile-time constant
        let package_doc: Document<'static> = match package_name {
            Some(pkg) => leaf::atom(pkg.to_string()),
            None => Document::Str("'none'"),
        };

        // ADR 0070 Phase 4: Emit ClassKind as atom (object | value | actor)
        let kind_doc: Document<'static> = match class.class_kind {
            ClassKind::Object => Document::Str("'object'"),
            ClassKind::Value => Document::Str("'value'"),
            ClassKind::Actor => Document::Str("'actor'"),
        };

        // ADR 0103: emit the declared sendability handle scope as an atom, only
        // when present — keeps meta output stable for the vast majority of
        // classes that declare none (mirrors the provenance keys' pattern).
        let handle_scope_doc: Document<'static> = match &class.handle_scope {
            Some(sym) => docvec![
                ",\n      'handle_scope' => ",
                leaf::atom(sym.name.to_string()),
            ],
            None => Document::Nil,
        };

        // ADR 0123 §1: emit the declared shape version, only when present —
        // same "keeps meta output stable for the vast majority of classes"
        // rationale as `handle_scope` above. `beamtalk_shape_migration:
        // migrate/3` already reads `shape_version` with a default of `1`
        // (BT-3536), so omission here is exactly the absent-means-1 contract.
        let shape_version_doc: Document<'static> = match &class.shape_version {
            Some(sv) => docvec![
                ",\n      'shape_version' => ",
                leaf::int_lit(i64::from(sv.version)),
            ],
            None => Document::Nil,
        };

        // ADR 0123 §2: `'shape_migrations' => #{N => Selector, ...}` — the
        // Rust↔Erlang conformance table `beamtalk_shape_migration:migrate/3`
        // reads instead of ever parsing a selector name itself. Only the
        // class's *own* `migrateFromVN:` class methods participate (chains
        // are per concrete class, not inherited — ADR 0123 §1). Omitted
        // when empty, matching `beamtalk_shape_chain`'s existing `#{}`
        // default (BT-3536).
        let shape_migrations_doc: Document<'static> = Self::meta_shape_migrations_entry(class);

        docvec![
            "~{'class' => ",
            leaf::atom(class_name),
            ",\n      'superclass' => ",
            leaf::atom(superclass_name),
            ",\n      'package' => ",
            package_doc,
            ",\n      'kind' => ",
            kind_doc,
            ",\n      'fields' => ",
            fields_doc,
            ",\n      'is_sealed' => ",
            is_sealed_doc,
            ",\n      'is_abstract' => ",
            is_abstract_doc,
            ",\n      'is_value' => ",
            is_value_doc,
            ",\n      'is_typed' => ",
            is_typed_doc,
            ",\n      'is_internal' => ",
            is_internal_doc,
            ",\n      'visibility' => ",
            visibility_doc,
            ",\n      'type_params' => ",
            type_params_doc,
            ",\n      'superclass_type_args' => ",
            superclass_type_args_doc,
            ",\n      'uses' => ",
            uses_doc,
            ",\n      'field_types' => ",
            field_types_doc,
            ",\n      'field_has_default' => ",
            field_has_default_doc,
            ",\n      'field_kinds' => ",
            field_kinds_doc,
            ",\n      'initialize_assigns' => ",
            initialize_assigns_doc,
            // BT-6644: whether a method on this class sends `fieldAt:put:` /
            // `perform:` (can add a field at run time). Cross-package readers
            // need it for the undeclared-field check.
            ",\n      'has_dynamic_field_writer' => ",
            Self::meta_bool(beamtalk_core::semantic_analysis::has_dynamic_field_writer(
                &class.methods,
            )),
            ",\n      'method_info' => ",
            method_info_doc,
            ",\n      'class_method_info' => ",
            class_method_info_doc,
            // The runtime ABI this module was compiled for (the runtime's load
            // gate reads it).
            ",\n      'module_abi' => ",
            leaf::int_lit(MODULE_ABI),
            // ADR 0103: sendability handle scope (omitted when undeclared).
            handle_scope_doc,
            // ADR 0123 §1/§2: declared shape version + migration table
            // (each omitted at their own default).
            shape_version_doc,
            shape_migrations_doc,
            Self::meta_required_fields_entry(class, provenance.aliases),
            Self::meta_init_required_fields_entry(class, provenance.aliases),
            Self::meta_secret_fields_entry(class, module),
            // ADR 0098 Phase 3: producing-toolchain identity (omitted when unknown).
            Self::meta_provenance_entries(provenance),
            Self::meta_process_bound_class_selectors_entry(provenance.in_caller_constructors),
            Self::meta_caller_safe_class_primitives_entry(class),
            Self::meta_constant_class_methods_entry(class),
            Self::meta_stdlib_trait_methods_entry(provenance.stdlib_trait_methods),
            Self::meta_direct_constructors_entry(provenance.direct_constructors),
            Self::meta_slot_getters_entry(class),
            Self::meta_long_selectors_entry(class),
            match provenance.defines_user_class_new1 {
                Some(true) => Document::Str(",\n      'defines_user_class_new1' => 'true'"),
                Some(false) => Document::Str(",\n      'defines_user_class_new1' => 'false'"),
                None => Document::Nil,
            },
            match provenance.defines_user_class_new0 {
                Some(true) => Document::Str(",\n      'defines_user_class_new0' => 'true'"),
                Some(false) => Document::Str(",\n      'defines_user_class_new0' => 'false'"),
                None => Document::Nil,
            },
            if provenance.overrides_collection_selector {
                Document::Str(",\n      'overrides_collection_selector' => 'true'")
            } else {
                Document::Nil
            },
            if provenance.overrides_species_construction {
                Document::Str(",\n      'overrides_species_construction' => 'true'")
            } else {
                Document::Nil
            },
            if provenance.threads_actor_state {
                Document::Str(",\n      'threads_actor_state' => 'true'")
            } else {
                Document::Nil
            },
            extra_entries,
            "\n    }~",
        ]
    }

    /// BT-6773: `'required_fields' => ['x', ...]`, including its leading
    /// separator: a `Value` class's own fields that have no default and whose
    /// type does not admit `nil`. `beamtalk_value_shape` reads it to answer
    /// `nil` for a missing field only where the type allows it. Omitted when
    /// empty.
    fn meta_required_fields_entry(
        class: &ClassDefinition,
        aliases: Option<&AliasRegistry>,
    ) -> Document<'static> {
        let Some(aliases) = aliases.filter(|_| class.class_kind == ClassKind::Value) else {
            return Document::Nil;
        };
        let required: Vec<String> = class
            .state
            .iter()
            .filter(|decl| {
                beamtalk_core::semantic_analysis::requires_definite_assignment(decl, aliases)
            })
            .map(|decl| decl.name.name.to_string())
            .collect();
        if required.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'required_fields' => ",
            Self::meta_atom_list(&required)
        ]
    }

    /// BT-7119: `'init_required_fields' => [{'x', #{"Integer"}#}, ...]`, including
    /// its leading separator: the class's own fields that must have a value once
    /// `initialize` has run (ADR 0124 §6), each with its type as text for the
    /// error. `beamtalk_actor_chain` reads it, with those of the superclasses,
    /// when an actor starts. A `Value` has no `initialize`; its counterpart is
    /// [`Self::meta_required_fields_entry`]. Omitted when empty.
    fn meta_init_required_fields_entry(
        class: &ClassDefinition,
        aliases: Option<&AliasRegistry>,
    ) -> Document<'static> {
        let Some(aliases) = aliases.filter(|_| class.class_kind != ClassKind::Value) else {
            return Document::Nil;
        };
        let required: Vec<Document<'static>> = class
            .state
            .iter()
            .filter(|decl| {
                beamtalk_core::semantic_analysis::requires_definite_assignment(decl, aliases)
            })
            .filter_map(|decl| {
                let type_text = decl.type_annotation.as_ref()?.type_name();
                Some(form::tuple([
                    leaf::atom(decl.name.name.to_string()),
                    leaf::binary_lit(&type_text),
                ]))
            })
            .collect();
        if required.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'init_required_fields' => [",
            join(required, &Document::Str(", ")),
            "]"
        ]
    }

    /// BT-6812: `'secret_fields' => ['x', ...]`, including its leading
    /// separator: the names in the class's own `class secretFields`.
    /// `beamtalk_value_redaction` reads it, with those of the superclasses,
    /// when a value is shown. Omitted when empty.
    fn meta_secret_fields_entry(class: &ClassDefinition, module: &Module) -> Document<'static> {
        let secret: Vec<String> =
            beamtalk_core::semantic_analysis::value_secrets::declared_secret_fields(module, class)
                .names()
                .iter()
                .map(|secret| secret.name.to_string())
                .collect();
        if secret.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'secret_fields' => ",
            Self::meta_atom_list(&secret)
        ]
    }

    /// Builds the `'shape_migrations' => #{N => Selector, ...}` meta entry
    /// (ADR 0123 §2), including its leading `,\n      ` separator — omitted
    /// entirely (`Document::Nil`) when the class declares no
    /// `migrateFromVN:` class methods, mirroring `handle_scope_doc`'s
    /// omit-when-absent convention above.
    fn meta_shape_migrations_entry(class: &ClassDefinition) -> Document<'static> {
        let migrations = declared_shape_migrations(class);
        if migrations.is_empty() {
            return Document::Nil;
        }

        let map = form::map_literal(migrations.into_iter().map(|(version, selector)| {
            (
                leaf::int_lit(i64::from(version)),
                leaf::atom(selector.to_string()),
            )
        }));
        docvec![",\n      'shape_migrations' => ", map]
    }

    /// ADR 0142 §1 rule 3 (BT-4299): `'process_bound_class_selectors' =>
    /// ['new', ...]`, including its leading separator — the class-side
    /// selectors that keep this class's class-process routing, from the one
    /// Rust list ([`ClassInfo::process_bound_class_selectors`]). Always
    /// emitted, so the runtime never keeps its own copy and can tell an older
    /// module (key absent) from a current one. The class's own constructors that
    /// run in the caller (`ClassHierarchy::in_caller_constructors_of`) are left
    /// out: a constructor on the list needs a process that outlives the caller
    /// (ADR 0167 §4).
    fn meta_process_bound_class_selectors_entry(
        in_caller_constructors: &[ecow::EcoString],
    ) -> Document<'static> {
        let selectors: Vec<String> = ClassInfo::process_bound_class_selectors()
            .iter()
            .filter(|s| !in_caller_constructors.iter().any(|own| own.as_str() == **s))
            .map(|s| (*s).to_string())
            .collect();
        docvec![
            ",\n      'process_bound_class_selectors' => ",
            Self::meta_atom_list(&selectors)
        ]
    }

    /// BT-4270: `'caller_safe_class_primitives' => ~{'signal:' =>
    /// 'classSignal:', ...}~`, each class-side selector whose body is exactly
    /// one of `Exception`'s caller-safe signal primitives and compiles to that
    /// raise ([`super::primitives::lowers_to_caller_safe_raise`]), mapped to
    /// the primitive. The runtime installs a class-literal signal send's
    /// caller-safe raise key, which names the primitive its hit arm raises
    /// through, only while the defining module's current metadata maps the
    /// selector to that same primitive, so a reload that replaces or swaps
    /// the body ends the caller-side raise. Omitted when the class has none,
    /// so only `Exception` changes.
    fn meta_caller_safe_class_primitives_entry(class: &ClassDefinition) -> Document<'static> {
        let class_name = class.name.name.as_str();
        let mut entries = Vec::new();
        for method in &class.class_methods {
            let Some(primitive) = method
                .quoted_primitive_name()
                .filter(|p| super::primitives::lowers_to_caller_safe_raise(class_name, p))
            else {
                continue;
            };
            entries.push((
                leaf::atom(method.selector.name().to_string()),
                leaf::atom(primitive.to_string()),
            ));
        }
        if entries.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'caller_safe_class_primitives' => ",
            form::map_literal(entries)
        ]
    }

    /// BT-4363: `'constant_class_methods' => ~{'protocolError' => 1, ...}~`,
    /// each class-side selector whose body is exactly one scalar literal
    /// ([`MethodDefinition::literal_constant_body`](beamtalk_core::ast::MethodDefinition::literal_constant_body)),
    /// mapped to the term that literal compiles to
    /// ([`Self::constant_value_doc`]; BT-4504: integer, float, string, symbol,
    /// character, `nil`, `true`, `false`). A class-literal send of such a
    /// selector answers the literal in place behind a constant-value key, which the
    /// runtime installs only while the class's metadata row, published from
    /// this entry on registration and reload, maps the selector to that same
    /// value, so a reload that changes or drops the body ends the inlining. Omitted when the class has none.
    fn meta_constant_class_methods_entry(class: &ClassDefinition) -> Document<'static> {
        let mut entries = Vec::new();
        for method in &class.class_methods {
            let Some(value) = method.literal_constant_body() else {
                continue;
            };
            entries.push((
                leaf::atom(safe_atom_name(&method.selector.name())),
                Self::constant_value_doc(&value),
            ));
        }
        if entries.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'constant_class_methods' => ",
            form::map_literal(entries)
        ]
    }

    /// BT-3916: emit `'stdlib_trait_methods' => [Selector, ...]`, the
    /// provisions of stdlib protocols flattened into this class. Omitted when
    /// the class has none, so only `uses: Enumerable`-style classes change.
    fn meta_stdlib_trait_methods_entry(selectors: &[String]) -> Document<'static> {
        if selectors.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'stdlib_trait_methods' => ",
            Self::meta_atom_list(selectors)
        ]
    }

    /// BT-7120: `'slot_getters' => ['x', ...]`, the generated getters of the class: a send of one to
    /// an instance answers that field and does nothing else. The runtime compares it with what the
    /// loaded callers rely on (`beamtalk_class_assumptions`). Omitted when the class has none.
    fn meta_slot_getters_entry(class: &ClassDefinition) -> Document<'static> {
        let getters = compute_auto_slot_methods(class).map_or(Vec::new(), |auto| auto.getters);
        if getters.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'slot_getters' => ",
            Self::meta_atom_list(&getters)
        ]
    }

    /// BT-7296: `'long_selectors' => ~{'kw_919a…' => <<"runId:worker:…">>, ...}~`,
    /// each selector of the class, of either side, that is too long for an atom, by
    /// the atom that stands for it everywhere else ([`safe_atom_name`]). A
    /// hash can't be turned back, and a compile that knows the class from its
    /// metadata alone needs the selector: a source file that sends it has it as
    /// written. Omitted when the class has none, as most have.
    fn meta_long_selectors_entry(class: &ClassDefinition) -> Document<'static> {
        let written = class.methods.iter().chain(&class.class_methods);
        let generated = compute_auto_slot_methods(class).map_or(Vec::new(), |auto| {
            auto.setters
                .iter()
                .map(|field| beamtalk_core::synthetic_selectors::with_star_selector(field))
                .chain(auto.keyword_constructor)
                .collect()
        });
        let entries: Vec<_> = written
            .map(|method| method.selector.name().to_string())
            .chain(generated)
            .filter_map(|selector| {
                let atom = safe_atom_name(&selector);
                (atom != selector).then(|| (leaf::atom(atom), leaf::binary_lit(&selector)))
            })
            .collect();
        if entries.is_empty() {
            return Document::Nil;
        }
        docvec![",\n      'long_selectors' => ", form::map_literal(entries)]
    }

    /// emit `'direct_constructors' => ['new', ...]`, the
    /// constructors dynamic sends may build in the caller. Omitted when
    /// the class has none, so only eligible classes change.
    fn meta_direct_constructors_entry(ctors: &[String]) -> Document<'static> {
        if ctors.is_empty() {
            return Document::Nil;
        }
        docvec![
            ",\n      'direct_constructors' => ",
            Self::meta_atom_list(ctors)
        ]
    }

    /// ADR 0098 Phase 3: emit the `beamtalk_version` / `otp_release` provenance
    /// keys for `__beamtalk_meta`, as binary string literals.
    ///
    /// Each key is emitted only when known: an older toolchain (and REPL/test
    /// codegen) leaves them absent, which `__beamtalk_meta` readers treat as a
    /// provenance miss (stale → recompile), never an error. Both values are
    /// compile-time literals from the CLI — never a runtime `erlang:system_info/1`
    /// call, which would bake the bare OTP release rather than the compound key.
    fn meta_provenance_entries(provenance: MetaProvenance<'_>) -> Document<'static> {
        let mut parts: Vec<Document<'static>> = Vec::new();
        if let Some(version) = provenance.beamtalk_version {
            parts.push(Document::Str(",\n      'beamtalk_version' => "));
            parts.push(leaf::binary_lit(version));
        }
        if let Some(otp_release) = provenance.otp_release {
            parts.push(Document::Str(",\n      'otp_release' => "));
            parts.push(leaf::binary_lit(otp_release));
        }
        Document::Vec(parts)
    }

    /// Builds a Core Erlang atom list document from a slice of string names.
    ///
    /// Example: `["field1", "field2"]` → `['field1', 'field2']`
    /// Empty slice → `[]`
    pub(super) fn meta_atom_list(names: &[String]) -> Document<'static> {
        if names.is_empty() {
            return Document::Str("[]");
        }
        let mut parts: Vec<Document<'static>> = Vec::new();
        parts.push(Document::Str("["));
        for (i, name) in names.iter().enumerate() {
            if i > 0 {
                parts.push(Document::Str(", "));
            }
            parts.push(leaf::atom(name.clone()));
        }
        parts.push(Document::Str("]"));
        Document::Vec(parts)
    }

    /// Produces the Core Erlang atom for a boolean value.
    pub(super) fn meta_bool(b: bool) -> Document<'static> {
        if b {
            Document::Str("'true'")
        } else {
            Document::Str("'false'")
        }
    }

    /// Builds a field-has-default map for `__beamtalk_meta/0`.
    ///
    /// Example: `[StateDecl{name: "count", default: Some(0)}]` → `~{'count' => 'true'}~`
    /// Empty slice → `~{}~`
    ///
    /// Cross-file consumers read this to identify typed-no-default fields when
    /// the class's AST is not in the current compilation unit.
    pub(super) fn meta_field_has_default_map(state: &[StateDeclaration]) -> Document<'static> {
        form::map_literal(state.iter().map(|s| {
            let flag = if s.default_value.is_some() {
                Document::Str("'true'")
            } else {
                Document::Str("'false'")
            };
            (leaf::atom(s.name.name.to_string()), flag)
        }))
    }

    /// Builds the `'field_kinds'` map for `__beamtalk_meta/0` (ADR 0124 §1):
    /// `'eager'` for every ordinary declaration, `'late'` for a `late state:`
    /// slot.
    ///
    /// Example: `[StateDecl{name: "proc", slot_kind: Late}]` → `~{'proc' => 'late'}~`
    /// Empty slice → `~{}~`
    pub(super) fn meta_field_kinds_map(state: &[StateDeclaration]) -> Document<'static> {
        form::map_literal(state.iter().map(|s| {
            let kind_doc: Document<'static> = match s.slot_kind {
                SlotKind::Eager => Document::Str("'eager'"),
                SlotKind::Late => Document::Str("'late'"),
            };
            (leaf::atom(s.name.name.to_string()), kind_doc)
        }))
    }

    /// Builds the `'initialize_assigns'` list for `__beamtalk_meta/0` (ADR
    /// 0124 A2a): the atom names of the slots this class's own `initialize`
    /// method definitely assigns, per
    /// [`beamtalk_core::semantic_analysis::analyze_initialize_assigns`]'s
    /// must-analysis over the method body.
    ///
    /// This is the class's *own* summary, not the flattened ADR 0078 chain —
    /// cross-file consumers compose it parent-first via
    /// `ClassHierarchy::all_initialize_assigns`.
    ///
    /// Example: an `initialize` that unconditionally assigns `socket` →
    /// `['socket']`. A class with no `initialize` → `[]`.
    pub(super) fn meta_initialize_assigns_list(class: &ClassDefinition) -> Document<'static> {
        let Some(initialize) = class
            .methods
            .iter()
            .find(|m| m.selector.name() == "initialize")
        else {
            return Self::meta_atom_list(&[]);
        };
        let assigns: Vec<String> =
            beamtalk_core::semantic_analysis::analyze_initialize_assigns(&initialize.body)
                .into_iter()
                .map(|s| s.to_string())
                .collect();
        Self::meta_atom_list(&assigns)
    }

    /// Builds a Core Erlang map of field name → declared type, in the encoding
    /// method signatures use ([`Self::type_annotation_to_meta_repr`]), or
    /// `'none'`.
    ///
    /// Example: `[StateDecl{name: "value", type: Integer}]` → `~{'value' => 'Integer'}~`
    /// Empty slice → `~{}~`
    pub(super) fn meta_field_types_map(
        state: &[StateDeclaration],
        class_type_params: &[TypeParamDecl],
    ) -> Document<'static> {
        form::map_literal(state.iter().map(|s| {
            let repr = s.type_annotation.as_ref().map_or(MetaTypeRepr::None, |ta| {
                Self::type_annotation_to_meta_repr(ta, class_type_params)
            });
            (
                leaf::atom(s.name.name.to_string()),
                Self::meta_type_repr_doc(&repr),
            )
        }))
    }

    pub(super) fn meta_instance_method_entries(
        class: &ClassDefinition,
        module: &Module,
        auto: Option<&AutoSlotMethods>,
        include_standalone: bool,
    ) -> Vec<MethodInfoEntry> {
        let sealed = class.seals_its_methods();
        let type_params = &class.type_params;
        let mut entries: Vec<MethodInfoEntry> = class
            .methods
            .iter()
            .map(|m| Self::meta_method_entry(m, class, type_params))
            .collect();
        // Standalone methods are excluded from __beamtalk_meta/0 (folded into the class, BT-4721)
        // but included in BuilderState.meta so init/1 can register their return types.
        if include_standalone {
            for standalone in module
                .method_definitions
                .iter()
                .filter(|m| m.class_name.name == class.name.name && !m.is_class_method)
            {
                entries.push(Self::meta_method_entry(
                    &standalone.method,
                    class,
                    type_params,
                ));
            }
        }
        // Synthesized accessors carry the same return types the hierarchy's
        // AST-built `MethodInfo`s record (`synthetic_selectors`), so a class
        // seen through this metadata — the REPL's view of an earlier input —
        // types `p withX: …` as the class, not as untyped (BT-4621).
        if let Some(auto) = auto {
            for field in &auto.getters {
                let return_type = class
                    .state
                    .iter()
                    .find(|slot| slot.name.name == field.as_str())
                    .and_then(beamtalk_core::synthetic_selectors::synthesized_getter_return_type)
                    .map_or(MetaTypeRepr::None, |dt| {
                        Self::declared_type_to_meta_repr(&dt, type_params)
                    });
                entries.push((field.clone(), 0, return_type, vec![], sealed, false));
            }
            for field in &auto.setters {
                let param_type = class
                    .state
                    .iter()
                    .find(|slot| slot.name.name == field.as_str())
                    .and_then(beamtalk_core::synthetic_selectors::synthesized_copy_param_type)
                    .map_or(MetaTypeRepr::None, |dt| {
                        Self::declared_type_to_meta_repr(&dt, type_params)
                    });
                entries.push((
                    AutoSlotMethods::with_star_selector(field),
                    1,
                    Self::synthesized_copy_return_repr(class),
                    vec![param_type],
                    sealed,
                    false,
                ));
            }
        }
        entries
    }

    /// Collects `MethodInfoEntry` tuples for all primary class methods of `class`,
    /// including the auto-generated keyword constructor for Value subclasses.
    pub(super) fn meta_class_method_entries(
        class: &ClassDefinition,
        module: &Module,
        auto: Option<&AutoSlotMethods>,
        include_standalone: bool,
    ) -> Vec<MethodInfoEntry> {
        let sealed = class.seals_its_methods();
        let type_params = &class.type_params;
        let mut entries: Vec<MethodInfoEntry> = class
            .class_methods
            .iter()
            .map(|m| Self::meta_method_entry(m, class, type_params))
            .collect();
        // Standalone methods are excluded from __beamtalk_meta/0 (folded into the class, BT-4721)
        // but included in BuilderState.meta so init/1 can register their return types.
        if include_standalone {
            for standalone in module
                .method_definitions
                .iter()
                .filter(|m| m.class_name.name == class.name.name && m.is_class_method)
            {
                entries.push(Self::meta_method_entry(
                    &standalone.method,
                    class,
                    type_params,
                ));
            }
        }
        if let Some(auto) = auto
            && let Some(kw_sel) = &auto.keyword_constructor
        {
            let arity = class.state.len();
            entries.push((
                safe_atom_name(kw_sel),
                arity,
                Self::synthesized_constructor_return_repr(class),
                class
                    .state
                    .iter()
                    .map(|slot| {
                        beamtalk_core::synthetic_selectors::synthesized_constructor_param_type(slot)
                            .map_or(MetaTypeRepr::None, |dt| {
                                Self::declared_type_to_meta_repr(&dt, type_params)
                            })
                    })
                    .collect(),
                sealed,
                false,
            ));
        }
        entries
    }

    /// The `method_info` return type of a synthesized `with*:` copy-setter on
    /// `class`: the shared
    /// [`beamtalk_core::synthetic_selectors::synthesized_copy_return_type`],
    /// converted like any declared return type.
    fn synthesized_copy_return_repr(class: &ClassDefinition) -> MetaTypeRepr {
        Self::declared_type_to_meta_repr(
            &beamtalk_core::synthetic_selectors::synthesized_copy_return_type(),
            &class.type_params,
        )
    }

    /// The `method_info` return type of the synthesized keyword constructor
    /// on `class`: the shared
    /// [`beamtalk_core::synthetic_selectors::synthesized_constructor_return_type`],
    /// converted like any declared return type.
    fn synthesized_constructor_return_repr(class: &ClassDefinition) -> MetaTypeRepr {
        Self::declared_type_to_meta_repr(
            &beamtalk_core::synthetic_selectors::synthesized_constructor_return_type(),
            &class.type_params,
        )
    }

    /// Converts a `MethodDefinition` into a `MethodInfoEntry`.
    ///
    /// ADR 0068: When `class_type_params` is non-empty, type annotations that reference
    /// a class-level type parameter emit `MetaTypeRepr::TypeParam` instead of a flat atom.
    ///
    /// The serialized `is_sealed` bit is `class.is_method_sealed(m)` — the same
    /// derivation `ClassInfo::from_class_definition` (`semantic_analysis/
    /// class_hierarchy/class_info.rs`) uses for a fresh-AST compile, so the
    /// BEAM-metadata path (the one the REPL uses to see an already-loaded
    /// project class) and the fresh-AST path agree. Every method of a `sealed`
    /// (non-`abstract`) class is sealed whether or not it carries the keyword (BT-5008).
    fn meta_method_entry(
        m: &MethodDefinition,
        class: &ClassDefinition,
        class_type_params: &[TypeParamDecl],
    ) -> MethodInfoEntry {
        let return_type = m.return_type.as_ref().map_or(MetaTypeRepr::None, |rt| {
            Self::type_annotation_to_meta_repr(rt, class_type_params)
        });
        let param_types: Vec<MetaTypeRepr> = m
            .parameters
            .iter()
            .map(|p| {
                p.type_annotation.as_ref().map_or(MetaTypeRepr::None, |ta| {
                    Self::type_annotation_to_meta_repr(ta, class_type_params)
                })
            })
            .collect();
        (
            // The atom a send of the selector carries, so dispatch finds the method.
            safe_atom_name(&m.selector.name()),
            m.selector.arity(),
            return_type,
            param_types,
            class.is_method_sealed(m),
            m.is_internal,
        )
    }

    /// Converts a `TypeAnnotation` into a `MetaTypeRepr`.
    ///
    /// Thin wrapper around [`Self::declared_type_to_meta_repr`] —
    /// converts to the span-free [`DeclaredType`] first and delegates, so the
    /// AST and the structured `MethodInfo`/generator paths share one
    /// conversion. See that function's doc for the per-variant rules.
    fn type_annotation_to_meta_repr(
        ta: &beamtalk_core::ast::TypeAnnotation,
        class_type_params: &[TypeParamDecl],
    ) -> MetaTypeRepr {
        Self::declared_type_to_meta_repr(&DeclaredType::from(ta), class_type_params)
    }

    /// Converts a [`DeclaredType`] into a `MetaTypeRepr`.
    ///
    /// ADR 0068: If a bare `Simple` name matches one of the class-level type
    /// parameters, it becomes a `TypeParam { name, index }`. A single
    /// uppercase-letter `Simple` name not among `class_type_params` becomes a
    /// method-local `TypeParam` (index `-1`). `Generic` types with
    /// parameters become `Generic { base, parameters }`, recursively.
    ///
    /// `Union`, `Singleton`, `Intersection` and `Difference` convert
    /// structurally, rather than to a flat atom of the rendered string.
    /// `SelfApplied` is a `Generic` with base `Self` (no class can have that
    /// name). So a long type cannot pass the 255-character atom limit.
    /// `SelfType`, `SelfClass` and `ClassOf` hold at most one name and are a
    /// flat `Atom` of the rendered string. The self-type renderings
    /// (`'Self'`, `'Self class'`, `'<Name> class'`) are recognised by
    /// `DeclaredType::parse` on the reader side, so they round-trip
    /// structurally despite the flat encoding (compiler-port's
    /// `self_type_return_survives_etf_meta`).
    fn declared_type_to_meta_repr(
        dt: &DeclaredType,
        class_type_params: &[TypeParamDecl],
    ) -> MetaTypeRepr {
        match dt {
            DeclaredType::Simple(name) => {
                // Check if this is a class-level type parameter
                if let Some(index) = class_type_params
                    .iter()
                    .position(|tp| tp.name.name == *name)
                {
                    MetaTypeRepr::TypeParam {
                        name: name.to_string(),
                        index: i32::try_from(index).unwrap_or(0),
                    }
                } else if name.len() == 1
                    && name.chars().next().is_some_and(|c| c.is_ascii_uppercase())
                {
                    // Single uppercase letter not in class type params → method-local type param
                    MetaTypeRepr::TypeParam {
                        name: name.to_string(),
                        index: -1,
                    }
                } else {
                    MetaTypeRepr::Atom(name.to_string())
                }
            }
            DeclaredType::Generic { base, parameters } => {
                Self::generic_meta_repr(base, parameters, class_type_params)
            }
            DeclaredType::SelfApplied(arguments) => {
                Self::generic_meta_repr("Self", arguments, class_type_params)
            }
            DeclaredType::Union(members) => MetaTypeRepr::Union(
                members
                    .iter()
                    .map(|m| Self::declared_type_to_meta_repr(m, class_type_params))
                    .collect(),
            ),
            DeclaredType::Singleton(name) => MetaTypeRepr::Singleton(name.to_string()),
            // A map shape (ADR 0147) is a flat `Dictionary` in metadata: its
            // field list is not carried.
            DeclaredType::Shape { .. } => MetaTypeRepr::Atom("Dictionary".to_string()),
            DeclaredType::Intersection { left, right } => MetaTypeRepr::Intersection(
                Box::new(Self::declared_type_to_meta_repr(left, class_type_params)),
                Box::new(Self::declared_type_to_meta_repr(right, class_type_params)),
            ),
            DeclaredType::Difference { base, excluded } => MetaTypeRepr::Difference(
                Box::new(Self::declared_type_to_meta_repr(base, class_type_params)),
                Box::new(Self::declared_type_to_meta_repr(
                    excluded,
                    class_type_params,
                )),
            ),
            // Flat atom string (see doc above).
            DeclaredType::SelfType | DeclaredType::SelfClass | DeclaredType::ClassOf(_) => {
                MetaTypeRepr::Atom(dt.to_string())
            }
        }
    }

    /// `{'generic', Base, Params}`, each parameter converted like any type.
    fn generic_meta_repr(
        base: &str,
        parameters: &[DeclaredType],
        class_type_params: &[TypeParamDecl],
    ) -> MetaTypeRepr {
        MetaTypeRepr::Generic {
            base: base.to_string(),
            parameters: parameters
                .iter()
                .map(|p| Self::declared_type_to_meta_repr(p, class_type_params))
                .collect(),
        }
    }

    /// Renders a `MetaTypeRepr` as a Core Erlang document.
    ///
    /// - `None` → `'none'`
    /// - `Atom("T")` → `'T'`
    /// - `TypeParam { name: "T", index: 0 }` → `{'type_param', 'T', 0}`
    /// - `Generic { base: "Result", params: [TypeParam T, Atom E] }` →
    ///   `{'generic', 'Result', [{'type_param', 'T', 0}, 'E']}`
    /// - `Union([Atom A, Atom B])` → `{'union', ['A', 'B']}`
    /// - `Singleton("north")` → `{'singleton', 'north'}`
    /// - `Intersection(A, B)` → `{'intersection', 'A', 'B'}`
    /// - `Difference(A, B)` → `{'difference', 'A', 'B'}`
    pub(super) fn meta_type_repr_doc(repr: &MetaTypeRepr) -> Document<'static> {
        match repr {
            MetaTypeRepr::None => Document::Str("'none'"),
            MetaTypeRepr::Atom(name) => leaf::atom(name.clone()),
            MetaTypeRepr::TypeParam { name, index } => docvec![
                "{'type_param', ",
                leaf::atom(name.clone()),
                ", ",
                leaf::int_lit(i64::from(*index)),
                "}"
            ],
            MetaTypeRepr::Generic { base, parameters } => {
                docvec![
                    "{'generic', ",
                    leaf::atom(base.clone()),
                    ", ",
                    Self::meta_type_repr_list_doc(parameters),
                    "}"
                ]
            }
            MetaTypeRepr::Union(members) => {
                docvec!["{'union', ", Self::meta_type_repr_list_doc(members), "}"]
            }
            MetaTypeRepr::Singleton(name) => {
                docvec!["{'singleton', ", leaf::atom(name.clone()), "}"]
            }
            MetaTypeRepr::Intersection(left, right) => docvec![
                "{'intersection', ",
                Self::meta_type_repr_doc(left),
                ", ",
                Self::meta_type_repr_doc(right),
                "}"
            ],
            MetaTypeRepr::Difference(base, excluded) => docvec![
                "{'difference', ",
                Self::meta_type_repr_doc(base),
                ", ",
                Self::meta_type_repr_doc(excluded),
                "}"
            ],
        }
    }

    /// Renders a `[MetaTypeRepr, ...]` Core Erlang list — the shared
    /// bracket/comma-join helper `Generic` and `Union` both use.
    fn meta_type_repr_list_doc(items: &[MetaTypeRepr]) -> Document<'static> {
        let mut parts: Vec<Document<'static>> = Vec::new();
        parts.push(Document::Str("["));
        for (i, item) in items.iter().enumerate() {
            if i > 0 {
                parts.push(Document::Str(", "));
            }
            parts.push(Self::meta_type_repr_doc(item));
        }
        parts.push(Document::Str("]"));
        Document::Vec(parts)
    }

    /// Builds a Core Erlang map of selector → method info map.
    ///
    /// Each entry: `'selector' => ~{'arity' => N, 'param_types' => [...], 'return_type' => ...}~`
    /// Empty slice → `~{}~`
    ///
    /// ADR 0068: `return_type` and `param_types` can now be tagged tuples for generic types.
    pub(super) fn meta_method_info_map(methods: &[MethodInfoEntry]) -> Document<'static> {
        form::map_literal(methods.iter().map(
            |(sel, arity, return_type, param_types, is_sealed, is_internal)| {
                let param_types_doc = if param_types.is_empty() {
                    Document::Str("[]")
                } else {
                    let mut pts: Vec<Document<'static>> = Vec::new();
                    pts.push(Document::Str("["));
                    for (j, pt) in param_types.iter().enumerate() {
                        if j > 0 {
                            pts.push(Document::Str(", "));
                        }
                        pts.push(Self::meta_type_repr_doc(pt));
                    }
                    pts.push(Document::Str("]"));
                    Document::Vec(pts)
                };
                let visibility_doc: Document<'static> = if *is_internal {
                    Document::Str("'internal'")
                } else {
                    Document::Str("'public'")
                };
                let info = form::map_literal([
                    (
                        leaf::atom("arity"),
                        leaf::int_lit(i64::try_from(*arity).unwrap_or(0)),
                    ),
                    (leaf::atom("param_types"), param_types_doc),
                    (
                        leaf::atom("return_type"),
                        Self::meta_type_repr_doc(return_type),
                    ),
                    (leaf::atom("is_sealed"), Self::meta_bool(*is_sealed)),
                    (leaf::atom("visibility"), visibility_doc),
                ]);
                (leaf::atom(sel.clone()), info)
            },
        ))
    }
}

#[cfg(test)]
mod tests;
