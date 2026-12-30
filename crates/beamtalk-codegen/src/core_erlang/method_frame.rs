// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `MethodFrame`: RAII guard for the method-body codegen prologue/epilogue
//! duplicated across the actor/value-type/class-method entry points.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Every method-body generator repeats the same ritual on entry — reset the
//! relevant version counter, push a fresh variable scope, clear per-method
//! parameter tracking, record the current selector, and bind each parameter
//! via `fresh_var` — and the same cleanup on exit: pop the scope and restore
//! the previous selector. Because that cleanup must run identically whether
//! the body lowers successfully or bails out through `?`, hand-rolling it at
//! each call site means an explicit `match { Err(e) => { <cleanup>; return
//! Err(e); } }` wherever the body generation can fail — easy to get out of
//! order, and only checked by eyeballing the diff.
//!
//! `MethodFrame` moves that cleanup into a `Drop` impl instead: it borrows
//! the generator exclusively for the guarded region — call sites reach the
//! generator's other methods and fields through `Deref`/`DerefMut` (e.g.
//! `frame.foo()` rather than `self.foo()`) — and its `Drop::drop` runs the
//! epilogue exactly once the frame value goes out of scope, on a normal
//! return *and* on an early `?` return alike, reproducing the order the
//! converted call site's hand-rolled prologue used.
//!
//! Every method-body entry point that repeated this ritual — actor instance
//! methods, value-type instance methods, class-side methods, sealed-method
//! functions, and the former extension-fun shapes (one function
//! parameterised by [`MethodBoundary`]) — now goes through `MethodFrame`,
//! each converted and verified independently (byte-identical codegen corpus
//! output) so a regression is bisectable to a single call site.

use super::CoreErlangGenerator;
use super::field_types::trusted_param_types;
use super::generator::body_state::BodyState;
use beamtalk_core::ast::MethodDefinition;
use beamtalk_core::semantic_analysis::stdlib_protocols::STDLIB_PACKAGE;

/// The class-object variable every class-method body reads as `self`.
pub(in crate::core_erlang) const CLASS_SELF_VAR: &str = "ClassSelf";

/// Which version counter [`MethodFrame::enter`] resets on entry — the one
/// axis that varies across the method-codegen call sites this guard
/// replaces. Grows one variant per call site as each is converted and
/// verified independently.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum MethodBoundary {
    /// Actor instance methods (`generate_actor_method`): resets the
    /// `gen_server` `State` version counter.
    Actor,
    /// Value-type instance methods (`generate_value_type_method`): resets
    /// the `Self{N}` snapshot version counter instead of the `State` one.
    ValueType,
    /// Class-side methods (`generate_class_method_functions`): resets the
    /// `State` counter, binds `self` to `ClassSelf` in the fresh scope, and marks
    /// `in_class_method` for the guarded region — all undone together on
    /// drop.
    ClassMethod,
}

/// RAII guard for a single method body's codegen scope. See the module docs
/// for the shape it replaces.
pub(in crate::core_erlang) struct MethodFrame<'a> {
    generator: &'a mut CoreErlangGenerator,
    prev_selector: Option<String>,
    /// `current_method_is_abstract` before `enter` (BT-6635).
    prev_is_abstract: bool,
    /// The method span current before `enter` (BT-4059 peel scope).
    prev_method_span: Option<beamtalk_core::source_analysis::Span>,
    /// The `|>` record current before `enter` (ADR 0145).
    prev_pipeline_sends: beamtalk_core::ast::PipelineSends,
    /// The collection-literal comments current before `enter` (BT-4708).
    prev_literal_comments: beamtalk_core::ast::LiteralComments,
    /// The method identity current before `enter` (BT-4415 guard keys).
    prev_guard_method: Option<super::guard_returns::MethodKey>,
    /// BT-5352: the definitely-assigned read set current before `enter`.
    prev_assigned_reads: std::collections::HashSet<beamtalk_core::source_analysis::Span>,
    boundary: MethodBoundary,
    /// `(source_text, source_path)` in effect before `enter` swapped in a
    /// flattened provision's protocol source (ADR 0127 §3); `None` when the
    /// method is the class's own and nothing was swapped.
    prev_source: Option<(Option<super::source_text::SourceText>, Option<String>)>,
    /// ADR 0133 Phase 3 (BT-3911): the enclosing body's per-body generator
    /// state ([`BodyState`]), parked here for the method's body, which starts
    /// from the default (a body lowered inside another one, a `ClassBuilder`
    /// fun's cascade in a loop body, inherits nothing). `None` once restored.
    outer_body: Option<BodyState>,
}

impl<'a> MethodFrame<'a> {
    /// Enters a method body's codegen scope: resets `boundary`'s version
    /// counter(s), pushes a fresh variable scope, clears per-method
    /// parameter tracking, records `method`'s selector as the current selector
    /// (restored to whatever it was before `enter` when the returned guard
    /// drops), and binds each of its parameters via `fresh_var`, recording
    /// the declared type of each one [`trusted_param_types`] trusts (a name
    /// the body never rebinds, BT-3921) for the operator fast-path
    /// classifiers. For
    /// [`MethodBoundary::ClassMethod`], also binds `self` to `ClassSelf` in
    /// the fresh scope and marks `in_class_method` (cleared again on drop)
    /// — both must happen after the scope push and before the parameter
    /// loop, matching the hand-rolled prologue this replaces. Returns the
    /// guard together with the bound parameter variable names, in
    /// declaration order.
    pub(in crate::core_erlang) fn enter(
        generator: &'a mut CoreErlangGenerator,
        method: &MethodDefinition,
        boundary: MethodBoundary,
    ) -> (Self, Vec<String>) {
        let outer_body = generator.park_body_state();
        match boundary {
            MethodBoundary::Actor => generator.reset_state_version(),
            MethodBoundary::ValueType => generator.reset_self_version(),
            MethodBoundary::ClassMethod => {
                generator.reset_state_version();
            }
        }
        generator.push_scope();
        generator.current_method_params.clear();
        generator.clear_method_param_types();
        let selector_name = method.selector.name();
        let prev_selector = generator
            .current_method_selector
            .replace(selector_name.to_string());
        let prev_is_abstract = std::mem::replace(
            &mut generator.current_method_is_abstract,
            method.is_abstract_body(),
        );
        let prev_method_span = generator.current_method_span.replace(method.span);
        let prev_pipeline_sends = std::mem::replace(
            &mut generator.current_pipeline_sends,
            method.pipeline_sends.clone(),
        );
        let prev_literal_comments = std::mem::replace(
            &mut generator.current_literal_comments,
            method.literal_comments.clone(),
        );
        let assigned_reads =
            super::late_assigned::definitely_assigned_reads(&method.body, &|receiver, selector| {
                generator.is_no_user_code_send(receiver, selector)
            });
        let prev_assigned_reads =
            std::mem::replace(&mut generator.definitely_assigned_reads, assigned_reads);
        let guard_method = super::guard_returns::MethodKey::of(method);
        let prev_guard_method = generator.current_guard_method.replace(guard_method);

        if boundary == MethodBoundary::ClassMethod {
            generator.bind_var("self", CLASS_SELF_VAR);
            generator.set_in_class_method(true);
        }

        let param_vars = method
            .parameters
            .iter()
            .map(|p| {
                let var_name = generator.fresh_var(&p.name.name);
                generator.current_method_params.push(var_name.clone());
                var_name
            })
            .collect();
        for (name, type_name) in trusted_param_types(method) {
            generator.record_method_param_type(name, type_name);
        }

        // A `uses:`-flattened method's spans are offsets into its protocol's
        // file, so for the duration of the frame map lines (and stamp the
        // `file` of line annotations) through that protocol's source.
        let is_class_method = boundary == MethodBoundary::ClassMethod;
        let protocol_source =
            generator.flattened_method_source(selector_name.as_str(), is_class_method);
        let prev_source = if !is_class_method
            && generator.flattened_method_lacks_source(selector_name.as_str())
        {
            // Flattened, but its protocol's source is not available: the spans
            // are offsets into a file we do not have, so any line mapped
            // through the user's text is made up. Emit no line annotations
            // (and let location labels read `offset N`) rather than stamp the
            // user's file with a made-up line.
            Some((generator.source_text.take(), generator.source_path.take()))
        } else {
            protocol_source.map(|protocol_source| {
                let prev_path = generator.source_path.clone();
                let prev_text = generator
                    .source_text
                    .replace(super::source_text::SourceText::new(
                        protocol_source.text.to_string(),
                    ));
                // A protocol with no path (REPL-defined) must not borrow the
                // user's: its lines count through the protocol's text, so
                // stamping them with the user's file would name a line of a
                // file they are not in (the stack-frame selector table would
                // then read them against the user's own methods). Bare line
                // annotations carry no file, and the renderer falls back.
                generator.source_path = protocol_source.path.as_deref().map(|path| {
                    embedded_protocol_path(
                        path,
                        protocol_source.package.as_deref(),
                        generator.package_root.as_deref(),
                    )
                });
                (prev_text, prev_path)
            })
        };

        (
            Self {
                generator,
                prev_selector,
                prev_is_abstract,
                prev_method_span,
                prev_pipeline_sends,
                prev_literal_comments,
                prev_guard_method,
                prev_assigned_reads,
                boundary,
                prev_source,
                outer_body: Some(outer_body),
            },
            param_vars,
        )
    }
}

/// The path of a protocol's file for the line annotations of a method that a class
/// has from it (BT-7296): relative to `package_root`, the root of the class's
/// package, whichever way the driver spelled it. A file of a path dependency
/// beside the package starts with `../`, so a project that moves with its
/// dependency has no directory of the machine in the module (BT-4940, BT-7302). The
/// way to a dependency elsewhere, declared with an absolute path, still names
/// directories, and one on another Windows drive stays absolute. The
/// stdlib's protocols come with the compiler: their path names no file here.
fn embedded_protocol_path(
    path: &str,
    package: Option<&str>,
    package_root: Option<&std::path::Path>,
) -> String {
    let (Some(root), false) = (package_root, package == Some(STDLIB_PACKAGE)) else {
        return path.to_string();
    };
    beamtalk_core::paths::canonicalize(path).map_or_else(
        |_| path.to_string(),
        |file| {
            beamtalk_core::paths::relative_to_dir(&file, root).map_or_else(
                || file.to_string_lossy().into_owned(),
                |relative| beamtalk_core::paths::slash_path(&relative),
            )
        },
    )
}

impl std::ops::Deref for MethodFrame<'_> {
    type Target = CoreErlangGenerator;

    fn deref(&self) -> &Self::Target {
        self.generator
    }
}

impl std::ops::DerefMut for MethodFrame<'_> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.generator
    }
}

impl Drop for MethodFrame<'_> {
    /// Pops the scope pushed by `enter`, restores the selector that was
    /// current before it, and — for [`MethodBoundary::ClassMethod`] — clears
    /// `in_class_method` again. The same cleanup the converted call sites'
    /// hand-rolled prologues ran on both their success and error paths, now
    /// run unconditionally once the guard goes out of scope regardless of
    /// which path the guarded region took.
    fn drop(&mut self) {
        self.generator.pop_scope();
        if self.boundary == MethodBoundary::ClassMethod {
            self.generator.set_in_class_method(false);
        }
        self.generator.current_method_selector = self.prev_selector.take();
        self.generator.current_method_is_abstract = self.prev_is_abstract;
        self.generator.current_method_span = self.prev_method_span.take();
        self.generator.current_pipeline_sends = std::mem::take(&mut self.prev_pipeline_sends);
        self.generator.current_literal_comments = std::mem::take(&mut self.prev_literal_comments);
        self.generator.current_guard_method = self.prev_guard_method.take();
        self.generator.definitely_assigned_reads = std::mem::take(&mut self.prev_assigned_reads);
        if let Some((text, path)) = self.prev_source.take() {
            self.generator.source_text = text;
            self.generator.source_path = path;
        }
        if let Some(outer) = self.outer_body.take() {
            self.generator.unpark_body_state(outer);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::embedded_protocol_path;

    /// The runtime resolves the path of a frame against the package of the class,
    /// so a file of another package keeps the way to it.
    #[test]
    fn a_protocol_path_leads_from_the_package_of_the_class() {
        let dir = tempfile::tempdir().unwrap();
        let base = beamtalk_core::paths::canonicalize(dir.path()).unwrap();
        let write = |name: &str| {
            let file = base.join(name);
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            std::fs::write(&file, "").unwrap();
            file.to_str().unwrap().to_string()
        };
        let own = write("app/src/shape.bt");
        let dependency = write("app/_build/deps/dep/src/loud.bt");
        let elsewhere = write("other/src/loud.bt");
        let root = base.join("app");
        let embedded =
            |path: &str, package: &str| embedded_protocol_path(path, Some(package), Some(&root));
        assert_eq!(embedded(&own, "app"), "src/shape.bt");
        assert_eq!(embedded(&dependency, "dep"), "_build/deps/dep/src/loud.bt");
        assert_eq!(embedded(&elsewhere, "other"), "../other/src/loud.bt");
        assert_eq!(
            embedded("stdlib/src/comparable.bt", "stdlib"),
            "stdlib/src/comparable.bt"
        );
        assert_eq!(embedded_protocol_path(&own, Some("app"), None), own);
    }
}
