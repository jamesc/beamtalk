// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Code generation options and results.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! [`CodegenOptions`] is the builder callers use to configure a
//! [`generate_module`](super::generate_module) call; [`GeneratedModule`] is
//! its warnings-carrying result.

use crate::core_erlang::primitive_bindings::PrimitiveBindingTable;
use beamtalk_core::semantic_analysis::PackageContext;
use beamtalk_core::source_analysis::{Diagnostic, DiagnosticCategory};
use ecow::EcoString;

/// Options for Core Erlang code generation.
///
/// Replaces the combinatorial explosion of `generate_with_*` functions
/// with a single options struct. Use [`CodegenOptions::new`] to create
/// default options, then chain builder methods to customize.
///
/// # Example
///
/// ```no_run
/// use beamtalk_codegen::core_erlang::{CodegenOptions, generate_module};
/// use beamtalk_core::ast::Module;
/// # use beamtalk_core::source_analysis::Span;
///
/// # let module = Module::new(Vec::new(), Span::new(0, 0));
/// let code = generate_module(&module, CodegenOptions::new("counter")
///     .with_source("value := 0"))?;
/// # Ok::<(), beamtalk_codegen::core_erlang::CodeGenError>(())
/// ```
#[derive(Debug, Clone)]
pub struct CodegenOptions {
    /// The Erlang module name to generate (ref-counted for O(1) clone).
    pub(in crate::core_erlang) module_name: EcoString,
    /// Original source text for `CompiledMethod` introspection.
    pub(in crate::core_erlang) source_text: Option<String>,
    /// Primitive binding table from compiled stdlib (ADR 0007).
    pub(in crate::core_erlang) bindings: Option<PrimitiveBindingTable>,
    /// Class name → compiled module name index for resolving cross-file class
    /// references in package mode.
    ///
    /// When populated, `compiled_module_name` checks this map first before
    /// falling back to the heuristic prefix approach. This allows classes in
    /// package subdirectories (e.g. `bt@pkg@sub@dir@class`) to be resolved
    /// correctly by all files in the package, regardless of where the caller
    /// lives in the directory tree.
    pub(in crate::core_erlang) class_module_index: std::collections::HashMap<String, String>,
    /// Class name → direct superclass name for all classes across all files.
    ///
    /// Populated during Pass 1 of package compilation alongside `class_module_index`.
    /// Used to enrich the per-file `ClassHierarchy` with cross-file inheritance
    /// information so that `is_actor_class` can resolve the full superclass chain
    /// even when the parent class is defined in another file.
    pub(in crate::core_erlang) class_superclass_index: std::collections::HashMap<String, String>,
    /// See [`Self::with_unsettled_classes`].
    pub(in crate::core_erlang) unsettled_classes: std::collections::HashSet<String>,
    /// See [`Self::with_unpinned_classes`].
    pub(in crate::core_erlang) unpinned_classes: std::collections::HashSet<String>,
    /// Source file path to embed as `beamtalk_source` module attribute.
    ///
    /// When set, the generated Core Erlang module includes:
    ///   `'beamtalk_source' = ["path/to/file.bt"]`
    /// This survives workspace restarts and is the definitive source of truth
    /// for `Behaviour >> sourceFile`. Absent for stdlib and `ClassBuilder` classes.
    pub(in crate::core_erlang) source_path: Option<String>,
    /// See [`Self::with_package_root`].
    pub(in crate::core_erlang) package_root: Option<std::path::PathBuf>,
    /// Whether this module is being compiled in stdlib mode.
    ///
    /// When true, the generated `register_class/0` emits `stdlibMode => true` in
    /// the builder state map, which tells `beamtalk_class_builder:register/1` to
    /// bypass the sealed-superclass check. This allows stdlib classes like Character
    /// (which extends sealed Integer) to load correctly via their `on_load` hooks.
    pub(in crate::core_erlang) stdlib_mode: bool,
    /// ADR 0050 Phase 4: pre-loaded class entries from BEAM metadata.
    /// Injected into the `ClassHierarchy` before codegen so user-defined REPL
    /// classes are visible to `is_actor_class` and related checks.
    ///
    /// Held in [`PackageContext`], which also carries the aliases and
    /// protocol sources below: the options of N files share one allocation
    /// ([`Self::with_package`]) instead of each owning copies.
    pub(in crate::core_erlang) package: std::sync::Arc<PackageContext>,
    /// Override for codegen diagnostics flag.
    /// `None` = read from `BEAMTALK_CODEGEN_DIAGNOSTICS` env var at generator creation.
    /// `Some(true/false)` = override the env var (used by tests).
    pub(in crate::core_erlang) codegen_diagnostics: Option<bool>,
    /// Test hook: record a synthetic `ThreadedIr` verifier finding after
    /// generation (see [`Self::with_injected_verifier_violation`]).
    pub(in crate::core_erlang) inject_verifier_violation: bool,
    /// Whether a constructor that runs in the caller is checked for resources
    /// it leaves there (see [`Self::with_constructor_check`]).
    pub(in crate::core_erlang) constructor_check: bool,
    /// ADR 0098 Phase 3: producing `BEAMTALK_VERSION` to bake into `__beamtalk_meta`.
    /// Set by the CLI via [`CodegenOptions::with_provenance`]; absent for REPL/tests.
    pub(in crate::core_erlang) beamtalk_version: Option<String>,
    /// ADR 0098 Phase 3: producing compound OTP version (`<release>-<erts>`) to
    /// bake into `__beamtalk_meta`. Set alongside `beamtalk_version`.
    pub(in crate::core_erlang) otp_release: Option<String>,
    /// Optional FFI type registry (ADR 0075) threaded to the
    /// return-type writeback pass so methods whose body type is inferred
    /// purely via an FFI call (e.g. `foo => Erlang lists reverse: x`) get
    /// `List` written back to `method_return_types` before codegen.
    pub(in crate::core_erlang) native_type_registry:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>>,
}

impl CodegenOptions {
    /// Creates default options with the given module name.
    pub fn new(module_name: &str) -> Self {
        Self {
            module_name: EcoString::from(module_name),
            source_text: None,
            bindings: None,
            class_module_index: std::collections::HashMap::new(),
            class_superclass_index: std::collections::HashMap::new(),
            unsettled_classes: std::collections::HashSet::new(),
            unpinned_classes: std::collections::HashSet::new(),
            source_path: None,
            package_root: None,
            stdlib_mode: false,
            package: std::sync::Arc::default(),
            codegen_diagnostics: None,
            inject_verifier_violation: false,
            constructor_check: false,
            beamtalk_version: None,
            otp_release: None,
            native_type_registry: None,
        }
    }

    /// ADR 0098 Phase 3: set the producing-toolchain identity baked into each
    /// module's `__beamtalk_meta/0` map. `beamtalk_version` is the full
    /// `BEAMTALK_VERSION`; `otp_release` is the compound `<release>-<erts>` key
    /// (the same the build stamp uses), `None` when OTP could not be probed.
    #[must_use]
    pub fn with_provenance(mut self, beamtalk_version: &str, otp_release: Option<&str>) -> Self {
        self.beamtalk_version = Some(beamtalk_version.to_string());
        self.otp_release = otp_release.map(String::from);
        self
    }

    /// Sets the source text for `CompiledMethod` introspection.
    #[must_use]
    pub fn with_source(mut self, source: &str) -> Self {
        self.source_text = Some(source.to_string());
        self
    }

    /// Sets the source text from an optional value.
    #[must_use]
    pub fn with_source_opt(mut self, source: Option<&str>) -> Self {
        self.source_text = source.map(String::from);
        self
    }

    /// Sets the primitive binding table (ADR 0007).
    #[must_use]
    pub fn with_bindings(mut self, bindings: PrimitiveBindingTable) -> Self {
        self.bindings = Some(bindings);
        self
    }

    /// Explicitly enable or disable codegen diagnostics, overriding the env var.
    #[must_use]
    pub fn with_codegen_diagnostics(mut self, enabled: bool) -> Self {
        self.codegen_diagnostics = Some(enabled);
        self
    }

    /// Test hook (BT-3724): after generation, record one synthetic
    /// `ThreadedIr` verifier finding through the release-mode path (the
    /// warning, without the debug-build hard failure), so a driver-level test
    /// can prove an `internal:` diagnostic surfaces and the build still
    /// succeeds without a release build or a real codegen bug.
    #[doc(hidden)]
    #[must_use]
    pub fn with_injected_verifier_violation(mut self) -> Self {
        self.inject_verifier_violation = true;
        self
    }

    /// Whether the [`Self::with_injected_verifier_violation`] test hook is
    /// set. Lets drivers that do not go through `generate_module_with_warnings`
    /// (the REPL expression path, BT-3778) honor the same hook.
    #[doc(hidden)]
    #[must_use]
    pub fn injects_verifier_violation(&self) -> bool {
        self.inject_verifier_violation
    }

    /// Sets the class module index for resolving cross-file class references.
    ///
    /// Maps Beamtalk class names (e.g. `"SchemeEnv"`) to their compiled Erlang
    /// module names (e.g. `"bt@sicp_example@scheme@env"`). When set, these
    /// mappings take precedence over the heuristic prefix approach in
    /// `compiled_module_name`, fixing subdirectory class dispatch.
    #[must_use]
    pub fn with_class_module_index(
        mut self,
        index: std::collections::HashMap<String, String>,
    ) -> Self {
        self.class_module_index = index;
        self
    }

    /// Sets the class superclass index for resolving cross-file inheritance.
    ///
    /// Maps Beamtalk class names to their direct superclass names. Used to
    /// enrich the per-file hierarchy so that `is_actor_class` can determine
    /// the correct codegen context for classes whose parents are in other files.
    #[must_use]
    pub fn with_class_superclass_index(
        mut self,
        index: std::collections::HashMap<String, String>,
    ) -> Self {
        self.class_superclass_index = index;
        self
    }

    /// The classes that this module is compiled against before the runtime has that version of
    /// them, while the files of a project load are loaded one by one (BT-7240). When they are compiled
    /// before the first is loaded, the ones that come sooner count as loaded (BT-7297). The module looks
    /// facts about them up when it runs: relied on, they would differ from what is loaded, and the
    /// class's guard would change for every caller and for good (BT-7120).
    #[must_use]
    pub fn with_unsettled_classes(mut self, classes: std::collections::HashSet<String>) -> Self {
        self.unsettled_classes = classes;
        self
    }

    /// Classes that are loaded later into a module whose name is not known yet (BT-7240): another
    /// class is in the one that their name gives. The module asks the runtime where they are, as
    /// it does for a class name that two packages declare (BT-4271).
    #[must_use]
    pub fn with_unpinned_classes(mut self, classes: std::collections::HashSet<String>) -> Self {
        self.unpinned_classes = classes;
        self
    }

    /// ADR 0050 Phase 4: pre-load user-class entries from BEAM metadata into
    /// the `CodegenOptions` so `generate_module` injects them into the hierarchy.
    #[must_use]
    pub fn with_class_hierarchy(
        mut self,
        classes: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    ) -> Self {
        std::sync::Arc::make_mut(&mut self.package).set_classes(classes);
        self
    }

    /// The package-level knowledge shared by every file of the compilation
    /// unit — cross-file classes, aliases and protocol sources — in place of
    /// [`Self::with_class_hierarchy`], [`Self::with_pre_loaded_aliases`] and
    /// [`Self::with_protocol_sources`], so N files' options point at one
    /// [`PackageContext`] rather than each carrying a copy.
    #[must_use]
    pub fn with_package(mut self, package: std::sync::Arc<PackageContext>) -> Self {
        self.package = package;
        self
    }

    /// Sets the source file path from an optional value.
    #[must_use]
    pub fn with_source_path_opt(mut self, path: Option<&str>) -> Self {
        self.source_path = path.map(String::from);
        self
    }

    /// Sets the root of the package that the compiled source is in, `None` outside a
    /// package. A method from a protocol (`uses:`) notes the protocol's file relative
    /// to it, as that is the root the runtime resolves a module's paths against
    /// (`beamtalk_source_path`).
    #[must_use]
    pub fn with_package_root(mut self, root: Option<std::path::PathBuf>) -> Self {
        self.package_root = root;
        self
    }

    /// Enables stdlib mode: generated `register_class/0` emits `stdlibMode => true`
    /// so the runtime bypasses the sealed-superclass check for stdlib loading.
    #[must_use]
    pub fn with_stdlib_mode(mut self, enabled: bool) -> Self {
        self.stdlib_mode = enabled;
        self
    }

    /// Emits the development check of ADR 0167 §4 around every constructor that
    /// runs in the caller: `beamtalk_constructor_check` logs a warning when one
    /// leaves a link, a monitor or an ETS table with the process that ran it.
    /// Off by default, and off in every optimised build
    /// ([`CompilerOptions::optimize_beam`](beamtalk_core::CompilerOptions::optimize_beam)),
    /// whose code must not name the check.
    #[must_use]
    pub fn with_constructor_check(mut self, enabled: bool) -> Self {
        self.constructor_check = enabled;
        self
    }

    /// Sets the native FFI type registry (ADR 0075) used by the
    /// return-type writeback pass, from an optional value.
    #[must_use]
    pub fn with_native_type_registry(
        mut self,
        registry: Option<
            std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>,
        >,
    ) -> Self {
        self.native_type_registry = registry;
        self
    }

    /// Sets pre-loaded type alias declarations from other modules
    /// in the same compilation unit, so `generate_module` can resolve a
    /// cross-module alias reference to a `user_type` reference in generated
    /// `-spec`/`-type` attributes instead of falling through to `any()`.
    /// Mirrors [`Self::with_class_hierarchy`]'s pre-loaded-metadata shape.
    #[must_use]
    pub fn with_pre_loaded_aliases(
        mut self,
        aliases: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    ) -> Self {
        std::sync::Arc::make_mut(&mut self.package).set_aliases(aliases);
        self
    }

    /// Supplies the source file each provision-bearing protocol was parsed
    /// from (ADR 0127 §3, "Source locations"; BT-3625).
    ///
    /// A `uses:`-flattened method keeps the spans of its *protocol's* file,
    /// so mapping them through this module's own source would attribute the
    /// method to the wrong line of the wrong file. With this map, codegen
    /// maps a flattened method's spans through its protocol's text and
    /// annotates it with the protocol's path, so BEAM line annotations and
    /// stack traces point at the protocol file. A protocol absent from the
    /// map (or a module with no `uses:`) is unaffected.
    #[must_use]
    pub fn with_protocol_sources(
        mut self,
        protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
    ) -> Self {
        std::sync::Arc::make_mut(&mut self.package).set_protocol_sources(protocol_sources);
        self
    }
}

/// Result of code generation including diagnostic warnings.
///
/// Returned by [`generate_module_with_warnings`]. Callers that need to surface
/// warnings (e.g., stateful blocks at Erlang boundaries) should use that function.
/// Callers that only need the generated code can use [`generate_module`] instead.
#[derive(Debug)]
pub struct GeneratedModule {
    /// The generated Core Erlang code.
    pub code: String,
    /// Diagnostic warnings emitted during code generation.
    ///
    /// Each entry is a structured [`Diagnostic`] with severity, source span, and
    /// message. Examples:
    /// - A stateful Beamtalk block was passed to an Erlang call site — mutations
    ///   inside the block will be silently dropped since Erlang cannot propagate
    ///   the updated `StateAcc` back to the Beamtalk caller.
    pub warnings: Vec<Diagnostic>,
}

impl GeneratedModule {
    /// Splits into the generated code and the diagnostics a driver surfaces:
    /// the `ThreadedIr` verifier diagnostics
    /// ([`DiagnosticCategory::InternalVerifier`], ADR 0111 amendment,
    /// BT-3724) and the opt-in codegen report hints
    /// ([`DiagnosticCategory::CodegenReport`]), which the generator emits only
    /// when `BEAMTALK_CODEGEN_DIAGNOSTICS=1` (or
    /// [`CodegenOptions::with_codegen_diagnostics`]) asked for them — the
    /// dynamic-site report among them (BT-4292). Every other codegen
    /// diagnostic is dropped, exactly as [`generate_module`] always did. The
    /// CLI build path uses this filter as is; the compiler-port handlers
    /// narrow it further to the verifier subset (`respond::with_verifier_warnings`).
    #[must_use]
    pub fn into_code_and_verifier_diagnostics(self) -> (String, Vec<Diagnostic>) {
        let surfaced = self
            .warnings
            .into_iter()
            .filter(|d| {
                d.category == Some(DiagnosticCategory::InternalVerifier)
                    || d.category == Some(DiagnosticCategory::CodegenReport)
            })
            .collect();
        (self.code, surfaced)
    }
}
