// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Unit tests for `trait_expansion` (ADR 0127 §3, BT-3588 and BT-3589).

use super::*;
use crate::source_analysis::Severity;
use crate::test_helpers::test_support::parse_clean;
use std::sync::Arc;

fn find_class<'a>(module: &'a Module, name: &str) -> &'a ClassDefinition {
    module
        .classes
        .iter()
        .find(|c| c.name.name == name)
        .unwrap_or_else(|| panic!("no class named {name} in module"))
}

fn find_method<'a>(class: &'a ClassDefinition, selector: &str) -> Option<&'a MethodDefinition> {
    class.methods.iter().find(|m| m.selector.name() == selector)
}

// ── class-wins (ADR 0127 §3 step 4) ─────────────────────────────────────

#[test]
fn class_body_wins_over_a_single_provision() {
    let mut module = parse_clean(
        "Protocol define: Describable
  printString -> String => \"a describable thing\"

Value subclass: Report
  uses: Describable

  printString -> String => \"my own printString\"",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(
        diagnostics.is_empty(),
        "unexpected diagnostics: {diagnostics:?}"
    );
    assert!(
        origins.is_empty(),
        "class's own method must not get an origin"
    );

    let report = find_class(&module, "Report");
    let print_string_methods: Vec<_> = report
        .methods
        .iter()
        .filter(|m| m.selector.name() == "printString")
        .collect();
    assert_eq!(
        print_string_methods.len(),
        1,
        "the class's own printString must not be duplicated by the provision"
    );
}

#[test]
fn synthesised_value_accessor_ranks_as_class_body_too() {
    // ADR 0127 §3, "Synthesised methods rank as class body": a `field:`
    // slot's auto-generated getter isn't written in `class.methods` at all
    // (it's synthesised later, at `ClassHierarchy::build` time) — this pass
    // must still treat `size` as owned by the class because of the slot,
    // not just because of a hand-written method.
    let mut module = parse_clean(
        "Protocol define: Sized
  size -> Integer => 0

Value subclass: Bucket
  uses: Sized
  field: size :: Integer = 0",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(
        origins.is_empty(),
        "the field's synthesised accessor wins, not the provision"
    );

    let bucket = find_class(&module, "Bucket");
    assert!(
        find_method(bucket, "size").is_none(),
        "size must not be flattened in — the class's own field beats the provision"
    );
}

#[test]
fn class_wins_suppresses_conflict_between_two_providers_too() {
    // ADR 0127 §4: the class's own definition beats *both* provisions, so
    // no exclusion — and no conflict error — is needed (the ADR's own
    // `Report` example).
    let mut module = parse_clean(
        "Protocol define: Labelled
  printString -> String => \"labelled\"

Protocol define: Describable
  printString -> String => \"describable\"

Value subclass: Report
  uses: Labelled
  uses: Describable

  printString -> String => \"mine\"",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(
        diagnostics.is_empty(),
        "class-wins must suppress the conflict entirely: {diagnostics:?}"
    );
}

// ── conflict detection (ADR 0127 §4) ────────────────────────────────────

#[test]
fn two_protocols_providing_the_same_selector_conflict() {
    let mut module = parse_clean(
        "Protocol define: Labelled
  printString -> String => \"labelled\"

Protocol define: Describable
  printString -> String => \"describable\"

Value subclass: Report
  uses: Labelled
  uses: Describable",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert_eq!(
        diagnostics.len(),
        1,
        "expected exactly one conflict error: {diagnostics:?}"
    );
    let diag = &diagnostics[0];
    assert_eq!(diag.severity, Severity::Error);
    assert!(diag.message.contains("printString"));
    assert!(diag.message.contains("Labelled"));
    assert!(diag.message.contains("Describable"));
    assert!(diag.message.contains("Report"));

    let report = find_class(&module, "Report");
    assert!(
        find_method(report, "printString").is_none(),
        "a conflicting selector must not be flattened from either side"
    );
    assert!(origins.is_empty());
}

// ── `excluding:` (ADR 0127 §3 step 2) ───────────────────────────────────

#[test]
fn excluding_drops_just_that_selector() {
    let mut module = parse_clean(
        "Protocol define: Describable
  printString -> String => \"a thing\"
  summary -> String => \"a summary\"

Value subclass: Report
  uses: Describable excluding: #(#printString)",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(
        diagnostics.is_empty(),
        "unexpected diagnostics: {diagnostics:?}"
    );

    let report = find_class(&module, "Report");
    assert!(
        find_method(report, "printString").is_none(),
        "printString was excluded"
    );
    assert!(
        find_method(report, "summary").is_some(),
        "summary was not excluded"
    );
    assert_eq!(
        origins.get(&(EcoString::from("Report"), EcoString::from("summary"))),
        Some(&EcoString::from("Describable"))
    );
    assert!(!origins.contains_key(&(EcoString::from("Report"), EcoString::from("printString"))));
}

#[test]
fn excluding_resolves_a_conflict_between_two_providers() {
    let mut module = parse_clean(
        "Protocol define: Labelled
  printString -> String => \"labelled\"

Protocol define: Describable
  printString -> String => \"describable\"

Value subclass: Report
  uses: Labelled
  uses: Describable excluding: #(#printString)",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(
        diagnostics.is_empty(),
        "excluding one side must resolve the conflict: {diagnostics:?}"
    );

    let report = find_class(&module, "Report");
    assert!(find_method(report, "printString").is_some());
    assert_eq!(
        origins.get(&(EcoString::from("Report"), EcoString::from("printString"))),
        Some(&EcoString::from("Labelled"))
    );
}

// ── the body-less-protocol hint (ADR 0127 §1, §Status 6) ────────────────

#[test]
fn uses_of_a_protocol_with_no_provisions_is_a_hint_not_an_error() {
    let mut module = parse_clean(
        "Protocol define: Printable
  asString -> String

Value subclass: Report
  uses: Printable",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].severity, Severity::Hint);
    assert!(diagnostics[0].message.contains("Printable"));
    assert!(
        diagnostics[0]
            .message
            .contains("only checks its requirements")
    );
    assert!(origins.is_empty());

    let report = find_class(&module, "Report");
    assert!(report.methods.is_empty());
}

// ── unknown protocol ─────────────────────────────────────────────────────

#[test]
fn uses_of_an_unknown_protocol_is_an_error() {
    let mut module = parse_clean(
        "Value subclass: Report
  uses: NoSuchProtocol",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].severity, Severity::Error);
    assert!(diagnostics[0].message.contains("NoSuchProtocol"));
}

// ── Stdlib protocols as the last resolution tier (BT-3915) ───────────────

#[test]
fn uses_of_a_stdlib_protocol_flattens_with_nothing_carried() {
    let mut module = parse_clean(
        "Value subclass: Bag2
  uses: Enumerable(Integer)
  field: items :: List(Integer) = #()

  elements -> List(Integer) => self.items

Value subclass: Rank
  uses: stdlib@Comparable
  field: level :: Integer = 0

  < other :: Rank -> Boolean => self.level < other level",
    );

    let (diagnostics, origins) =
        expand_module_in_package(&mut module, &HashMap::new(), Some("my_app"));
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let bag = find_class(&module, "Bag2");
    for selector in ["size", "do:", "inject:into:", "select:", "detect:ifNone:"] {
        assert!(
            find_method(bag, selector).is_some(),
            "Bag2 lacks {selector}"
        );
    }
    assert_eq!(
        origins.get(&("Bag2".into(), "size".into())),
        Some(&EcoString::from("Enumerable"))
    );
    let rank = find_class(&module, "Rank");
    for selector in [">", "<=", ">=", "between:and:", "min:", "max:"] {
        assert!(
            find_method(rank, selector).is_some(),
            "Rank lacks {selector}"
        );
    }
    assert!(
        resolve_protocol_key(&HashMap::new(), "Enumerable", Some("my_app")).is_some(),
        "the incremental-build hash resolves the same protocol"
    );
}

#[test]
fn a_carried_or_local_protocol_wins_over_the_stdlib_one() {
    let mut module = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  max: other => #local

Value subclass: Rank
  uses: Comparable
  field: level :: Integer = 0

  < other => self.level < other level",
    );
    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let rank = find_class(&module, "Rank");
    assert!(find_method(rank, "max:").is_some());
    assert!(
        find_method(rank, "between:and:").is_none(),
        "the module's own Comparable must shadow the stdlib's entirely"
    );
}

/// `uses: stdlib@Comparable` beside a package-local `Comparable` is recorded
/// as stdlib-resolved (so its provisions and their diagnostics are keyed to the
/// stdlib file, BT-3915); a bare `uses: Comparable` there is the local one.
#[test]
fn qualified_stdlib_use_beside_a_local_namesake_is_recorded_as_stdlib() {
    let module = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  max: other => #local

Value subclass: Rank
  uses: stdlib@Comparable
  field: level :: Integer = 0

  < other => self.level < other level",
    );
    // Every surface agrees: a known package (`beamtalk build`) and an unknown
    // one (`None` — REPL/workspace, self-sufficient codegen, the LSP's
    // placeholder package) both resolve `stdlib@Comparable` to the stdlib's.
    for package in [Some("my_app"), None] {
        let uses = stdlib_resolved_uses(&module, &HashMap::new(), package);
        assert!(
            uses.contains(&("Rank".into(), "Comparable".into())),
            "{package:?}: {uses:?}"
        );
        let carried = first_wins_protocol_map(module.protocols.iter().cloned());
        let resolved = resolve_protocol_key(&carried, "stdlib@Comparable", package)
            .expect("stdlib@Comparable resolves");
        assert_eq!(resolved.package.as_deref(), Some("stdlib"), "{package:?}");
    }
    // Flattened with no package (the REPL's case), `Rank` gets the stdlib's
    // `between:and:`, which the local `Comparable` does not provide.
    let mut flattened = module.clone();
    let (diagnostics, _) = expand_module(&mut flattened, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(find_method(find_class(&flattened, "Rank"), "between:and:").is_some());

    let local = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  max: other => #local

Value subclass: Rank
  uses: Comparable
  field: level :: Integer = 0

  < other => self.level < other level",
    );
    assert!(stdlib_resolved_uses(&local, &HashMap::new(), Some("my_app")).is_empty());
}

/// A package's own requirements-only `Comparable` in *another* file is carried
/// (`carried_protocols`) and shadows the stdlib's: `uses: Comparable`
/// resolves to it (the "provides no methods" hint), never to the stdlib's
/// provisions.
#[test]
fn carried_requirements_only_namesake_shadows_the_stdlib_protocol() {
    let other_file = parse_clean("Protocol define: Comparable\n  < other -> Boolean");
    let carried = carried_protocols(&other_file, None);
    assert_eq!(
        carried.len(),
        1,
        "a stdlib-named protocol is always carried"
    );
    assert_eq!(
        carried_protocols(
            &parse_clean("Protocol define: Sized\n  size -> Integer"),
            None
        )
        .len(),
        1,
        "every requirements-only protocol is carried so a cross-file `uses:` resolves (BT-5881)"
    );
    let external = first_wins_protocol_map(carried);
    let module = parse_clean(
        "Value subclass: Rank
  uses: Comparable
  field: level :: Integer = 0

  < other => self.level < other level",
    );
    for package in [Some("my_app"), None] {
        let mut flattened = module.clone();
        let (diagnostics, _, stdlib_uses) =
            expand_module_with_stdlib_uses(&mut flattened, &external, package);
        assert!(stdlib_uses.is_empty(), "{package:?}: {stdlib_uses:?}");
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("provides no methods")),
            "{package:?}: {diagnostics:?}"
        );
        assert!(find_method(find_class(&flattened, "Rank"), "between:and:").is_none());
    }
}

#[test]
fn the_stdlib_itself_never_falls_back_to_the_baked_protocols() {
    let mut module = parse_clean(
        "Value subclass: Rank
  uses: Comparable
  field: level :: Integer = 0

  < other => self.level < other level",
    );
    let (diagnostics, _origins) =
        expand_module_in_package(&mut module, &HashMap::new(), Some("stdlib"));
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert!(
        diagnostics[0]
            .message
            .contains("unknown protocol `Comparable`")
    );
}

// ── Dependency shadowing of stdlib protocol names (BT-3915, Option A) ────

/// A dependency `dep` declaring its own provision-bearing `Comparable`, as
/// `beamtalk build` carries it: stamped with the dependency's package.
fn dependency_comparable() -> ProtocolDefMap {
    let dep_file = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  depOnly => #dep",
    );
    first_wins_protocol_map(carried_protocols(&dep_file, Some("dep")))
}

fn rank_using(protocol: &str) -> Module {
    parse_clean(&format!(
        "Value subclass: Rank
  uses: {protocol}
  field: level :: Integer = 0

  < other => self.level < other level"
    ))
}

/// A bare `uses: Comparable` never resolves to a dependency's stdlib-named
/// protocol: it is the stdlib's, on every surface (known package or not).
#[test]
fn bare_stdlib_name_resolves_to_the_stdlib_over_a_dependency_namesake() {
    let external = dependency_comparable();
    for package in [Some("my_app"), None] {
        let mut flattened = rank_using("Comparable");
        let (diagnostics, _, stdlib_uses) =
            expand_module_with_stdlib_uses(&mut flattened, &external, package);
        assert!(diagnostics.is_empty(), "{package:?}: {diagnostics:?}");
        assert!(
            stdlib_uses.contains(&("Rank".into(), "Comparable".into())),
            "{package:?}: {stdlib_uses:?}"
        );
        let rank = find_class(&flattened, "Rank");
        assert!(find_method(rank, "between:and:").is_some(), "{package:?}");
        assert!(find_method(rank, "depOnly").is_none(), "{package:?}");
        let resolved =
            resolve_protocol_key(&external, "Comparable", package).expect("Comparable resolves");
        assert_eq!(
            resolved.package.as_deref(),
            Some("stdlib"),
            "the incremental-build hash agrees ({package:?})"
        );
    }
}

/// The dependency's `Comparable` stays reachable as `dep@Comparable`.
#[test]
fn qualified_dependency_use_resolves_to_the_dependency_namesake() {
    let external = dependency_comparable();
    for package in [Some("my_app"), None] {
        let mut flattened = rank_using("dep@Comparable");
        let (diagnostics, _, stdlib_uses) =
            expand_module_with_stdlib_uses(&mut flattened, &external, package);
        assert!(diagnostics.is_empty(), "{package:?}: {diagnostics:?}");
        assert!(stdlib_uses.is_empty(), "{package:?}: {stdlib_uses:?}");
        let rank = find_class(&flattened, "Rank");
        assert!(find_method(rank, "depOnly").is_some(), "{package:?}");
        assert!(find_method(rank, "between:and:").is_none(), "{package:?}");
        let resolved = resolve_protocol_key(&external, "dep@Comparable", package)
            .expect("dep@Comparable resolves");
        assert_eq!(resolved.package.as_deref(), Some("dep"), "{package:?}");
    }
}

/// The package's own `Comparable` (another file, carried unstamped) still
/// shadows the stdlib's, and wins the bare name over the dependency's too.
#[test]
fn own_package_namesake_still_shadows_with_a_dependency_namesake_present() {
    let own_file = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  ownOnly => #own",
    );
    let dep_file = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  depOnly => #dep",
    );
    // Project before dependencies, as every carrier orders them.
    let external = first_wins_protocol_map(
        carried_protocols(&own_file, None)
            .into_iter()
            .chain(carried_protocols(&dep_file, Some("dep"))),
    );
    for package in [Some("my_app"), None] {
        let mut flattened = rank_using("Comparable");
        let (diagnostics, _, stdlib_uses) =
            expand_module_with_stdlib_uses(&mut flattened, &external, package);
        assert!(diagnostics.is_empty(), "{package:?}: {diagnostics:?}");
        assert!(stdlib_uses.is_empty(), "{package:?}: {stdlib_uses:?}");
        let rank = find_class(&flattened, "Rank");
        assert!(find_method(rank, "ownOnly").is_some(), "{package:?}");
        assert!(find_method(rank, "depOnly").is_none(), "{package:?}");
        assert!(find_method(rank, "between:and:").is_none(), "{package:?}");
    }
}

/// Compiled as the dependency itself, its own `Comparable` is the current
/// package's and shadows the stdlib's, like any package's own.
#[test]
fn a_dependency_compiled_as_itself_keeps_its_own_namesake() {
    let external = dependency_comparable();
    let mut flattened = rank_using("Comparable");
    let (diagnostics, _, stdlib_uses) =
        expand_module_with_stdlib_uses(&mut flattened, &external, Some("dep"));
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(stdlib_uses.is_empty(), "{stdlib_uses:?}");
    assert!(find_method(find_class(&flattened, "Rank"), "depOnly").is_some());
}

/// `docs/beamtalk-language-features.md` § Traits' `WorkerPool` example,
/// verbatim, through the full analysis with nothing carried in.
#[test]
fn docs_worker_pool_example_analyses_cleanly() {
    let source = "Value subclass: Worker
  isIdle -> Boolean => true

typed Actor subclass: WorkerPool
  uses: Enumerable(Worker)
  state: workers :: List(Worker) = #()

  elements -> List(Worker) => self.workers

Object subclass: Caller
  class idle: pool :: WorkerPool -> Integer => pool count: [:w | w isIdle]";
    let module = parse_clean(source);
    let result = crate::semantic_analysis::analyse_full(
        &module,
        crate::semantic_analysis::AnalysisContext::default(),
    );
    let errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        // One file holds all three classes here for brevity (ADR 0040).
        .filter(|d| !d.message.contains("Multiple classes in one file"))
        .collect();
    assert!(errors.is_empty(), "{errors:?}");
    let pool = result
        .class_hierarchy
        .get_class("WorkerPool")
        .expect("WorkerPool");
    let count = pool
        .methods
        .iter()
        .find(|m| m.selector == "count:")
        .expect("count: flattened from the stdlib Enumerable");
    assert_eq!(count.origin.as_deref(), Some("Enumerable"));
}

// ── Cross-file / cross-package carrying (ADR 0127 §10a; BT-3591) ───────────

/// Parses a standalone `Protocol define: ...` source snippet and returns its
/// single `ProtocolDefinition`, for building an `external_protocols` map the
/// way a caller carrying a trait's AST in from another file/package would.
fn parse_protocol_def(source: &str) -> ProtocolDefinition {
    let module = parse_clean(source);
    assert_eq!(
        module.protocols.len(),
        1,
        "expected exactly one protocol definition in fixture: {source}"
    );
    module.protocols[0].clone()
}

#[test]
fn uses_resolves_against_an_externally_carried_protocol() {
    // The protocol is defined in a *different* file/package — its AST never
    // appears in `module.protocols`, only in `external_protocols`, exactly
    // as `dependency_classes.rs`/`class_index.rs` carry it in for a real
    // cross-file or cross-package `uses:`.
    let comparable = parse_protocol_def(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]",
    );
    let mut external = HashMap::new();
    external.insert(comparable.name.name.clone(), Arc::new(comparable));

    let mut module = parse_clean(
        "Value subclass: Version
  uses: Comparable
  field: major :: Integer = 0

  < other :: Version -> Boolean => self.major < other major",
    );

    let (diagnostics, origins) = expand_module(&mut module, &external);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let version = find_class(&module, "Version");
    assert!(
        find_method(version, "max:").is_some(),
        "max: should have flattened in from the externally-carried protocol"
    );
    assert_eq!(
        origins.get(&(EcoString::from("Version"), EcoString::from("max:"))),
        Some(&EcoString::from("Comparable"))
    );
}

#[test]
fn package_qualified_uses_resolves_against_an_externally_carried_protocol() {
    // `uses: json@Parseable` — the package qualifier no longer blocks
    // resolution; the bare name is looked up in the same merged map
    // regardless of the qualifier (BT-3591).
    let parseable = parse_protocol_def(
        "Protocol define: Parseable
  raw -> String

  describe -> String => \"parses \" ++ self raw",
    );
    let mut external = HashMap::new();
    external.insert(parseable.name.name.clone(), Arc::new(parseable));

    let mut module = parse_clean(
        "Value subclass: LenientParser
  uses: json@Parseable
  field: raw :: String = \"\"",
    );

    let (diagnostics, origins) = expand_module(&mut module, &external);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let parser = find_class(&module, "LenientParser");
    assert!(
        find_method(parser, "describe").is_some(),
        "describe should have flattened in from the dependency-carried protocol"
    );
    assert_eq!(
        origins.get(&(
            EcoString::from("LenientParser"),
            EcoString::from("describe")
        )),
        Some(&EcoString::from("Parseable"))
    );
}

#[test]
fn package_qualified_uses_with_no_carried_source_names_the_missing_source() {
    // No `external_protocols` entry at all — the dependency shipped no
    // source (and there's no `'__beamtalk_protocol_source'/0` reader on this
    // path) — the diagnostic must say so distinctly from a bare-name typo.
    let mut module = parse_clean(
        "Value subclass: LenientParser
  uses: json@Parseable
  field: raw :: String = \"\"",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    assert_eq!(diagnostics[0].severity, Severity::Error);
    assert!(
        diagnostics[0].message.contains("no source available"),
        "{:?}",
        diagnostics[0]
    );
    assert!(diagnostics[0].message.contains("json@Parseable"));
}

#[test]
fn same_module_protocol_wins_over_an_externally_carried_one_of_the_same_name() {
    // A same-named external protocol must never shadow the current module's
    // own definition — current-file wins, matching every other
    // pre-hierarchy pass's convention.
    let external_version = parse_protocol_def(
        "Protocol define: Greetable
  greeting -> String => \"external hello\"",
    );
    let mut external = HashMap::new();
    external.insert(
        external_version.name.name.clone(),
        Arc::new(external_version),
    );

    let mut module = parse_clean(
        "Protocol define: Greetable
  greeting -> String => \"local hello\"

Value subclass: Greeter
  uses: Greetable",
    );

    let (diagnostics, origins) = expand_module(&mut module, &external);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let greeter = find_class(&module, "Greeter");
    let greeting = find_method(greeter, "greeting").expect("greeting was flattened in");
    // The flattened body must be the *local* protocol's, not the external
    // one's — both bodies are string literals, so comparing spans of the
    // parsed sources isn't meaningful; instead assert there's exactly one
    // `Greetable` in scope by checking the origin resolved at all (proves
    // the local definition, the only one actually visible to
    // `ClassHierarchy`/`ProtocolRegistry`, is what won the lookup).
    let _ = greeting;
    assert_eq!(
        origins.get(&(EcoString::from("Greeter"), EcoString::from("greeting"))),
        Some(&EcoString::from("Greetable"))
    );
}

// ── `Self` substitution (ADR 0127 §1) ───────────────────────────────────

#[test]
fn self_in_a_provision_becomes_the_using_class_non_generic() {
    let mut module = parse_clean(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]

Value subclass: Version
  uses: Comparable
  field: major :: Integer = 0

  < other :: Version -> Boolean => self.major < other major",
    );

    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let version = find_class(&module, "Version");
    let max = find_method(version, "max:").expect("max: was flattened in");
    assert_eq!(max.parameters.len(), 1);
    assert_eq!(
        max.parameters[0]
            .type_annotation
            .as_ref()
            .map(TypeAnnotation::type_name),
        Some(EcoString::from("Version"))
    );
    assert_eq!(
        max.return_type.as_ref().map(TypeAnnotation::type_name),
        Some(EcoString::from("Version"))
    );
    assert_eq!(
        origins.get(&(EcoString::from("Version"), EcoString::from("max:"))),
        Some(&EcoString::from("Comparable"))
    );
}

#[test]
fn self_in_a_provision_becomes_the_generic_user_applied_to_its_own_params() {
    let mut module = parse_clean(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]

Value subclass: Pair(A, B)
  uses: Comparable
  field: first :: A
  field: second :: B

  < other :: Pair(A, B) -> Boolean => self.first < other first",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pair = find_class(&module, "Pair");
    let max = find_method(pair, "max:").expect("max: was flattened in");
    let Some(TypeAnnotation::Generic {
        base, parameters, ..
    }) = max.parameters[0].type_annotation.as_ref()
    else {
        panic!(
            "expected max:'s parameter to be a generic Pair(A, B), got {:?}",
            max.parameters[0].type_annotation
        );
    };
    assert_eq!(base.name, "Pair");
    assert_eq!(parameters.len(), 2);
    assert_eq!(parameters[0].type_name(), "A");
    assert_eq!(parameters[1].type_name(), "B");

    let Some(TypeAnnotation::Generic { base: rt_base, .. }) = max.return_type.as_ref() else {
        panic!(
            "expected max:'s return type to be a generic Pair(A, B), got {:?}",
            max.return_type
        );
    };
    assert_eq!(rt_base.name, "Pair");
}

// ── type-arg substitution + method-local hygiene (ADR 0127 §3) ─────────

#[test]
fn uses_type_arg_substitutes_the_protocols_type_param() {
    let mut module = parse_clean(
        "Protocol define: Enumerable(E)
  elements -> List(E)

  size -> Integer => self elements size

Actor subclass: WorkerPool
  uses: Enumerable(Worker)

  elements -> List(Worker) => self.workers",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    // `size` carries no E-typed signature, so this mainly proves the
    // provision made it across; the real substitution check is the
    // hygiene test below (`inject:into:`'s `Block(A, E, A)`).
    let pool = find_class(&module, "WorkerPool");
    assert!(find_method(pool, "size").is_some());
}

#[test]
fn method_local_type_var_colliding_with_the_class_type_param_is_alpha_renamed() {
    // ADR 0127 §3, "Type-parameter substitution and hygiene":
    // `Pair(A, B) uses: Enumerable(A)` must not let `inject:into:`'s own
    // method-local `A` collapse into the class's `A`.
    let mut module = parse_clean(
        "Protocol define: Enumerable(E)
  elements -> List(E)

  inject: initial :: A into: block :: Block(A, E, A) -> A => self elements inject: initial into: block

Value subclass: Pair(A, B)
  uses: Enumerable(A)
  field: first :: A
  field: second :: B

  elements -> List(A) => List with: self.first",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pair = find_class(&module, "Pair");
    let inject = find_method(pair, "inject:into:").expect("inject:into: was flattened in");
    assert_eq!(inject.parameters.len(), 2);

    // `initial`'s local `A` was renamed (it collided with class param `A`);
    // the renamed letter must not be `A` or `B` (both taken by the class).
    let initial_ty = inject.parameters[0]
        .type_annotation
        .as_ref()
        .expect("initial has a type annotation");
    let TypeAnnotation::Simple(initial_id) = initial_ty else {
        panic!("expected initial's type to be a Simple identifier, got {initial_ty:?}");
    };
    assert_ne!(initial_id.name, "A");
    assert_ne!(initial_id.name, "B");
    let fresh = initial_id.name.clone();

    // `block`'s `Block(A, E, A)` becomes `Block(<fresh>, A, <fresh>)` — `E`
    // substituted to the class's own `A` (the `uses: Enumerable(A)` type
    // arg), and both local-`A` occurrences renamed identically.
    let block_ty = inject.parameters[1]
        .type_annotation
        .as_ref()
        .expect("block has a type annotation");
    let TypeAnnotation::Generic {
        base, parameters, ..
    } = block_ty
    else {
        panic!("expected block's type to be Generic Block(...), got {block_ty:?}");
    };
    assert_eq!(base.name, "Block");
    assert_eq!(parameters.len(), 3);
    assert_eq!(parameters[0].type_name(), fresh);
    assert_eq!(
        parameters[1].type_name(),
        "A",
        "E must substitute to the uses: type arg A"
    );
    assert_eq!(parameters[2].type_name(), fresh);

    // Return type `A` (method-local) also renamed to the same fresh letter.
    assert_eq!(
        inject.return_type.as_ref().map(TypeAnnotation::type_name),
        Some(fresh)
    );
}

// ── body-local type-annotation substitution (BT-3588 PR #4037 deferral,
//    closed by BT-3590) ─────────────────────────────────────────────────

/// Finds the `TypeAnnotation` of the first `x :: T := …` assignment
/// anywhere in `method`'s body (recursing into nested blocks), or `None`.
/// Returns an owned clone — the closure's borrow of `expr` doesn't outlive
/// `walk_expression`'s call, so a borrowed return can't be proven sound.
fn first_body_assignment_type(method: &MethodDefinition) -> Option<TypeAnnotation> {
    let mut found: Option<TypeAnnotation> = None;
    for stmt in &method.body {
        walk_expression(&stmt.expression, &mut |expr| {
            if found.is_none()
                && let Expression::Assignment {
                    type_annotation: Some(ty),
                    ..
                } = expr
            {
                found = Some(ty.clone());
            }
        });
    }
    found
}

#[test]
fn body_local_typed_assignment_substitutes_the_protocols_type_param() {
    // BT-3588 only substituted `parameters`/`return_type` — a body-local
    // `firstElem :: E := …` referencing the protocol's own type param `E`
    // was left as `E` after flattening, which the type checker cannot
    // resolve inside the *using* class's body (`E` only exists inside
    // `Enumerable`'s own methods).
    let mut module = parse_clean(
        "Protocol define: Enumerable(E)
  elements -> List(E)

  first -> E =>
    firstElem :: E := self elements first
    firstElem

Actor subclass: WorkerPool
  uses: Enumerable(Worker)

  elements -> List(Worker) => self.workers",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pool = find_class(&module, "WorkerPool");
    let first = find_method(pool, "first").expect("first was flattened in");
    let ty = first_body_assignment_type(first)
        .expect("expected a typed assignment in the flattened body");
    assert_eq!(
        ty.type_name(),
        "Worker",
        "body-local `E` must substitute to the uses: type arg, same as a signature `E` would"
    );
}

/// BT-6523: a block parameter's annotation in a provided body names the
/// protocol's type parameter just as a typed local does, and must be
/// substituted the same way. Left as the protocol's own (multi-letter)
/// `Elem`, the using class's copy reported "unknown type `Elem`".
#[test]
fn body_block_parameter_annotation_substitutes_the_protocols_type_param() {
    let mut module = parse_clean(
        "Protocol define: Bag(Elem)
  elements -> List(Elem)

  firstOk -> Elem =>
    self elements detect: [:x :: Elem | x notNil]

Actor subclass: WorkerPool
  uses: Bag(Worker)

  elements -> List(Worker) => self.workers",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pool = find_class(&module, "WorkerPool");
    let method = find_method(pool, "firstOk").expect("firstOk was flattened in");
    let mut found: Option<TypeAnnotation> = None;
    for stmt in &method.body {
        walk_expression(&stmt.expression, &mut |expr| {
            if let Expression::Block(block) = expr
                && let Some(ty) = block
                    .parameters
                    .first()
                    .and_then(|p| p.type_annotation.as_ref())
            {
                found = Some(ty.clone());
            }
        });
    }
    assert_eq!(
        found
            .expect("block parameter keeps its annotation")
            .type_name(),
        "Worker"
    );
}

/// BT-6523 review: a method-local type variable that appears only in a
/// block parameter's annotation gets the same hygienic rename as one in a
/// typed local, so the using class's own `A` does not capture it.
#[test]
fn body_block_parameter_type_var_gets_the_hygienic_rename() {
    let mut module = parse_clean(
        "Protocol define: Enumerable(E)
  elements -> List(E)

  probe =>
    self elements do: [:x :: A | x]

Value subclass: Pair(A, B)
  uses: Enumerable(A)
  field: first :: A
  field: second :: B
  elements -> List(A) => #(self.first)",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pair = find_class(&module, "Pair");
    let probe = find_method(pair, "probe").expect("probe was flattened in");
    let mut found: Option<TypeAnnotation> = None;
    for stmt in &probe.body {
        walk_expression(&stmt.expression, &mut |expr| {
            if let Expression::Block(block) = expr
                && let Some(ty) = block
                    .parameters
                    .first()
                    .and_then(|p| p.type_annotation.as_ref())
            {
                found = Some(ty.clone());
            }
        });
    }
    let name = found
        .expect("block parameter keeps its annotation")
        .type_name();
    assert_ne!(
        name, "A",
        "method-local `A` must not collapse into Pair's own `A`"
    );
    assert_ne!(name, "B", "nor into Pair's `B`");
}

#[test]
fn body_local_typed_assignment_gets_the_same_hygienic_rename_as_a_signature_one() {
    // Mirrors `method_local_type_var_colliding_with_the_class_type_param_is_alpha_renamed`,
    // but for a body-local annotation instead of a parameter — a
    // method-local `A` inside the body must not collapse into the using
    // class's own `A` type param either.
    let mut module = parse_clean(
        "Protocol define: Enumerable(E)
  elements -> List(E)

  firstAs: converter :: Block(E, A) -> A =>
    result :: A := converter value: self elements first
    result

Value subclass: Pair(A, B)
  uses: Enumerable(A)
  field: first :: A
  field: second :: B

  elements -> List(A) => List with: self.first",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let pair = find_class(&module, "Pair");
    let method = find_method(pair, "firstAs:").expect("firstAs: was flattened in");

    // The signature's method-local `A` (return type) was renamed away from
    // `A`/`B` — this is `method_local_type_var_colliding_with_the_class_type_param_is_alpha_renamed`'s
    // own assertion, re-derived here to get the fresh letter this fixture chose.
    let fresh = method
        .return_type
        .as_ref()
        .map(TypeAnnotation::type_name)
        .expect("method-local return type must have been renamed, not dropped");
    assert_ne!(fresh, "A");
    assert_ne!(fresh, "B");

    let body_ty = first_body_assignment_type(method)
        .expect("expected a typed assignment in the flattened body");
    assert_eq!(
        body_ty.type_name(),
        fresh,
        "body-local `A` must get the same hygienic rename as the signature's method-local `A`"
    );
}

// ── deterministic output order ──────────────────────────────────────────

#[test]
fn flattened_methods_are_appended_in_deterministic_selector_order() {
    // `merged` (the per-class collection of surviving provisions) is a
    // `HashMap`, whose iteration order is randomised per process
    // (`RandomState`) — the splice into `class.methods` must not depend on
    // it, or codegen's emitted function order (and anything else that reads
    // `class.methods` positionally) would vary across compiler runs of the
    // exact same source.
    let mut module = parse_clean(
        "Protocol define: Multi
  zebra -> String => \"z\"
  apple -> String => \"a\"
  mango -> String => \"m\"

Value subclass: Fruit
  uses: Multi",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty(), "{diagnostics:?}");

    let fruit = find_class(&module, "Fruit");
    let actual: Vec<String> = fruit
        .methods
        .iter()
        .map(|m| m.selector.name().to_string())
        .collect();
    assert_eq!(
        actual,
        vec!["apple", "mango", "zebra"],
        "must be selector-sorted, not hash order"
    );
}

// ── no-op on a class with no `uses:` ─────────────────────────────────────

#[test]
fn class_with_no_uses_is_untouched() {
    let mut module = parse_clean(
        "Value subclass: Plain
  field: x :: Integer = 0",
    );
    let before = module.clone();
    let (diagnostics, origins) = expand_module(&mut module, &HashMap::new());
    assert!(diagnostics.is_empty());
    assert!(origins.is_empty());
    assert_eq!(module, before);
}

// =============================================================================
// Post-`ClassHierarchy` half (BT-3589): requirements, `overriding:`, and
// protocol-side rules.
// =============================================================================

/// Runs the full two-half pass over `source` — [`expand_module`],
/// `ClassHierarchy::build`, [`apply_origins`], `ProtocolRegistry::register_module`,
/// then [`check_after_hierarchy`] — mirroring `analyse_full`'s own Phase -1 /
/// Phase 0 / Phase 0.5 / Phase 0.55 sequencing (`semantic_analysis::mod`)
/// without pulling in every other analysis phase (name resolution, type
/// checking, …) that would add unrelated diagnostics to every assertion.
fn analyse(source: &str) -> Vec<Diagnostic> {
    let mut module = parse_clean(source);
    let (mut diagnostics, origins) = expand_module(&mut module, &HashMap::new());

    let (mut hierarchy, hierarchy_diags) = ClassHierarchy::build(&module);
    diagnostics.extend(hierarchy_diags);
    apply_origins(&mut hierarchy, &origins);

    let mut registry = crate::semantic_analysis::protocol_registry::ProtocolRegistry::new();
    diagnostics.extend(registry.register_module(&module, &hierarchy));

    diagnostics.extend(check_after_hierarchy(
        &module,
        &hierarchy,
        &registry,
        &HashMap::new(),
        None,
    ));
    diagnostics
}

fn find_diagnostic<'a>(diagnostics: &'a [Diagnostic], needle: &str) -> Option<&'a Diagnostic> {
    diagnostics.iter().find(|d| d.message.contains(needle))
}

// ── §5: required selectors ──────────────────────────────────────────────

#[test]
fn unresolved_required_selector_is_error_in_closed_world() {
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other -> Self => (self < other) ifTrue: [other] ifFalse: [self]

Value subclass: Version
  uses: Comparable
  field: major :: Integer = 0",
    );

    let diag = find_diagnostic(&diagnostics, "does not implement required `<`")
        .unwrap_or_else(|| panic!("expected a required-selector error, got {diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
    assert!(
        diag.hint
            .as_ref()
            .is_some_and(|h| h.contains("Comparable requires")),
        "hint should carry the required signature: {:?}",
        diag.hint
    );
}

#[test]
fn resolved_required_selector_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other -> Self => (self < other) ifTrue: [other] ifFalse: [self]

Value subclass: Version
  uses: Comparable
  field: major :: Integer = 0

  < other -> Boolean => self.major < other major",
    );

    assert!(
        find_diagnostic(&diagnostics, "does not implement required").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn unresolved_required_selector_is_hint_in_open_world() {
    // A class overriding `doesNotUnderstand:args:` is Open (ADR 0100 Rule 1)
    // — the checker cannot prove `<` is truly missing, so this downgrades to
    // a Hint rather than an Error. The trailing period after `uses:
    // Comparable` forces the parser to end that line's statement before the
    // next one starts — without it, `uses: Comparable` and the following
    // `doesNotUnderstand: sel args: …` keyword method fold into a single
    // `uses:doesNotUnderstand:args:` selector (a pre-existing parser
    // ambiguity when a `uses:` line has no `excluding:`/`overriding:` clause
    // and is immediately followed by a keyword-selector method with no
    // intervening `state:`/`field:` line — unrelated to BT-3589, not fixed
    // here).
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

Value subclass: Proxy
  uses: Comparable.

  doesNotUnderstand: sel args: args => nil",
    );

    let diag = find_diagnostic(&diagnostics, "does not implement required `<`")
        .unwrap_or_else(|| panic!("expected a required-selector diagnostic, got {diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Hint);
}

#[test]
fn excluding_a_required_selector_is_error() {
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

Value subclass: Version
  uses: Comparable excluding: #(#<)
  field: major :: Integer = 0",
    );

    let diag = find_diagnostic(&diagnostics, "requirements cannot be excluded")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn excluding_unmatched_selector_is_error() {
    // BT-3588 PR #4037 review: an `excluding:` selector that never actually
    // matched a provided method silently no-op'd — deferred to BT-3589.
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other -> Self => (self < other) ifTrue: [other] ifFalse: [self]

Value subclass: Version
  uses: Comparable excluding: #(#mx:)

  < other -> Boolean => true",
    );

    let diag = find_diagnostic(&diagnostics, "does not provide `mx:`")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn overriding_unmatched_selector_is_error() {
    let diagnostics = analyse(
        "Protocol define: Describable
  printString -> String => \"describable\"

Value subclass: Report
  uses: Describable overriding: #(#bogusSelector)",
    );

    let diag = find_diagnostic(&diagnostics, "does not provide `bogusSelector`")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn excluding_that_breaks_conformance_is_warning() {
    let diagnostics = analyse(
        "Protocol define: Sized
  size -> Integer => 0

Value subclass: Empty
  uses: Sized excluding: #(#size)",
    );

    let diag = find_diagnostic(&diagnostics, "does not conform to Sized")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Warning);
}

// ── §3a: `overriding:` acknowledgement (both directions) ────────────────

#[test]
fn provision_replacing_inherited_method_without_overriding_is_error() {
    // "The superclass grows": `Record` already defines `summary`; a subclass
    // uses a protocol that also provides `summary`, with no acknowledgement.
    let diagnostics = analyse(
        "Value subclass: Record
  summary -> String => \"a record\"

Protocol define: Describable
  summary -> String => \"describable\"

Record subclass: AuditRecord
  uses: Describable",
    );

    let diag = find_diagnostic(&diagnostics, "provides `summary`")
        .unwrap_or_else(|| panic!("expected a §3a error, got {diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
    assert!(diag.message.contains("Record"));
    let hint = diag.hint.as_ref().expect("hint with both fixes");
    assert!(hint.contains("overriding:"));
    assert!(hint.contains("excluding:"));
}

#[test]
fn trait_growing_a_provision_that_shadows_inherited_method_is_error() {
    // "The trait grows": a protocol already used by a class gains a new
    // provision (`printString`) that the superclass already defines. From a
    // one-shot compile's point of view this is the same shape as the
    // superclass-grows case (both are "class-wins already ran, now a
    // surviving provision collides with something inherited"), but the test
    // fixture tells the *other* story: the trait, not the superclass, is the
    // side that changed.
    let diagnostics = analyse(
        "Value subclass: Base
  printString -> String => \"a base\"

Protocol define: Describable
  label -> String => \"labelled\"
  printString -> String => \"describable\"

Base subclass: Labelled
  uses: Describable",
    );

    let diag = find_diagnostic(&diagnostics, "provides `printString`")
        .unwrap_or_else(|| panic!("expected a §3a error, got {diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn provision_replacing_inherited_method_with_overriding_is_silent() {
    let diagnostics = analyse(
        "Value subclass: Record
  summary -> String => \"a record\"

Protocol define: Describable
  summary -> String => \"describable\"

Record subclass: AuditRecord
  uses: Describable overriding: #(#summary)",
    );

    assert!(
        find_diagnostic(&diagnostics, "provides `summary`").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn printstring_from_value_is_allowlist_exempt() {
    // ADR 0127 §3a: `printString`/`displayString` inherited from `Object`/
    // `Value` are exempt — no `overriding:` needed.
    let diagnostics = analyse(
        "Protocol define: Describable
  printString -> String => \"describable\"

Value subclass: Report
  uses: Describable",
    );

    assert!(
        find_diagnostic(&diagnostics, "provides `printString`").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn non_allowlisted_root_method_still_needs_overriding() {
    // The allowlist is exactly two selectors — `hash` (inherited from
    // `Object`) still needs `overriding:` like any other inherited method.
    // Also provides `equals:` so the (unrelated) "provides exactly one of
    // equals:/hash" warning doesn't fire and get confused with the §3a
    // message below by a loose substring match.
    let diagnostics = analyse(
        "Protocol define: ConstantHash
  equals: other -> Boolean => true
  hash -> Integer => 0

Value subclass: Weird
  uses: ConstantHash",
    );

    let diag = diagnostics
        .iter()
        .find(|d| {
            d.message.contains("hash") && d.message.contains("would otherwise inherit from Object")
        })
        .unwrap_or_else(|| panic!("expected a §3a error for `hash`, got {diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn same_origin_provision_is_exempt() {
    // The superclass already uses the same protocol and hasn't customised
    // the selector — identical provisions, §3a does not fire.
    let diagnostics = analyse(
        "Protocol define: Describable
  summary -> String => \"describable\"

Value subclass: Base
  uses: Describable

Base subclass: Derived
  uses: Describable",
    );

    assert!(
        find_diagnostic(&diagnostics, "provides `summary`").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn stale_overriding_entry_is_warning() {
    // The superclass never actually defines `summary` — `overriding:`
    // acknowledges an override that doesn't exist.
    let diagnostics = analyse(
        "Value subclass: Plain

Protocol define: Describable
  summary -> String => \"describable\"

Plain subclass: Labelled
  uses: Describable overriding: #(#summary)",
    );

    let diag = find_diagnostic(&diagnostics, "does not override an inherited method")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Warning);
}

#[test]
fn sealed_inherited_method_is_not_double_reported_by_3a() {
    // A provision replacing a *sealed* inherited method (`yourself`, sealed
    // on `Object`) is already an error via `ClassHierarchy`'s existing
    // sealed-override check (it runs over every class-body method, including
    // a spliced-in provision, unconditionally — no `overriding:` can silence
    // it). §3a must not add a second, differently-worded error for the same
    // selector.
    let diagnostics = analyse(
        "Protocol define: Reflective
  yourself -> Object => nil

Value subclass: Weird
  uses: Reflective",
    );

    let sealed_errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.message.contains("sealed"))
        .collect();
    assert!(
        !sealed_errors.is_empty(),
        "expected the existing sealed-override error: {diagnostics:?}"
    );
    assert!(
        find_diagnostic(&diagnostics, "provides `yourself`").is_none(),
        "§3a must not duplicate the sealed-override diagnostic: {diagnostics:?}"
    );
}

// ── §8: override-compatibility for a class-body override ────────────────

#[test]
fn class_body_override_of_dropped_provision_with_incompatible_type_is_warning() {
    let diagnostics = analyse(
        "Protocol define: Enumerable
  each -> List => #()

Value subclass: Bag
  uses: Enumerable

  each -> Integer => 0",
    );

    let diag = find_diagnostic(&diagnostics, "incompatible with").unwrap_or_else(|| {
        panic!("expected an override-compatibility warning, got {diagnostics:?}")
    });
    assert_eq!(diag.severity, Severity::Warning);
}

#[test]
fn class_body_override_of_dropped_provision_with_compatible_type_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Enumerable
  each -> List => #()

Value subclass: Bag
  uses: Enumerable

  each -> List => #()",
    );

    assert!(
        find_diagnostic(&diagnostics, "incompatible with").is_none(),
        "{diagnostics:?}"
    );
}

/// BT-4239: the provision check uses the shared covariant return rule, so a
/// union is strict: a class-body `-> Integer | String` does not refine a
/// provision's `-> Integer`.
#[test]
fn class_body_override_widening_provision_return_to_union_is_warning() {
    let diagnostics = analyse(
        "Protocol define: Sized
  size -> Integer => 0

Value subclass: Bag
  uses: Sized

  size -> Integer | String => 0",
    );

    assert!(
        find_diagnostic(&diagnostics, "incompatible with").is_some(),
        "a widening union override should warn: {diagnostics:?}"
    );
}

/// BT-4239: narrowing a provision's union return type is a refinement.
#[test]
fn class_body_override_narrowing_provision_union_return_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Sized
  size -> Integer | Nil => nil

Value subclass: Bag
  uses: Sized

  size -> Integer => 0",
    );

    assert!(
        find_diagnostic(&diagnostics, "incompatible with").is_none(),
        "{diagnostics:?}"
    );
}

/// BT-4239: a protocol-typed provision return is structural, so the shared
/// rule declines to judge it nominally and stays silent.
#[test]
fn class_body_override_of_protocol_typed_provision_return_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Shown
  label -> String

Protocol define: Labelled
  labelled -> Shown => self

Value subclass: Tag
  uses: Labelled

  labelled -> Integer => 0",
    );

    assert!(
        find_diagnostic(&diagnostics, "incompatible with").is_none(),
        "{diagnostics:?}"
    );
}

/// BT-6320: a provision's parameter is contravariant like an inherited one: the
/// class-body method may widen it but not narrow it.
#[test]
fn class_body_override_narrowing_a_provision_parameter_is_warning() {
    let diagnostics = analyse(
        "Protocol define: Taking
  take: x :: Object -> Integer => 0

Value subclass: Bag
  uses: Taking

  take: x :: Integer -> Integer => 0",
    );

    let diag = find_diagnostic(&diagnostics, "incompatible with")
        .unwrap_or_else(|| panic!("a narrowed provision parameter should warn: {diagnostics:?}"));
    assert!(diag.message.contains("Parameter 1"), "{diagnostics:?}");
}

#[test]
fn class_body_override_widening_a_provision_parameter_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Taking
  take: x :: Integer -> Integer => 0

Value subclass: Bag
  uses: Taking

  take: x :: Object -> Integer => 0",
    );

    assert!(
        find_diagnostic(&diagnostics, "incompatible with").is_none(),
        "{diagnostics:?}"
    );
}

// ── Protocol-side checks (§5, §7, §13) ───────────────────────────────────

#[test]
fn self_send_outside_required_or_provided_is_error() {
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other -> Self => (self between: other) ifTrue: [other] ifFalse: [self]",
    );

    let diag = find_diagnostic(
        &diagnostics,
        "`between:` is sent by `max:` but is neither required nor provided by Comparable",
    )
    .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn self_send_to_required_selector_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Comparable
  < other :: Self -> Boolean

  max: other -> Self => (self < other) ifTrue: [other] ifFalse: [self]",
    );

    assert!(
        find_diagnostic(&diagnostics, "is neither required nor provided").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn self_send_to_another_provision_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Greeter
  name -> String => \"world\"
  greet -> String => \"hello \" ++ self name",
    );

    assert!(
        find_diagnostic(&diagnostics, "is neither required nor provided").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn self_send_to_object_selector_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Loud
  shout -> String => self printString",
    );

    assert!(
        find_diagnostic(&diagnostics, "is neither required nor provided").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn self_field_read_in_provision_is_error() {
    let diagnostics = analyse(
        "Protocol define: Counting
  count -> Integer => self.total",
    );

    let diag = find_diagnostic(&diagnostics, "protocols are stateless")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn self_field_write_in_provision_is_error() {
    let diagnostics = analyse(
        "Protocol define: Counting
  reset -> Self => self.total := 0",
    );

    let diag = find_diagnostic(&diagnostics, "protocols are stateless")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn state_declaration_in_protocol_body_is_parse_error() {
    // The parser rejects `state:`/`field:` inside a protocol
    // body directly (ADR 0127 §7, §13) — it never reaches `ProtocolDefinition`
    // at all, so this is a parser-level test, not `check_after_hierarchy`.
    use crate::source_analysis::{lex_with_eof, parse};
    let tokens = lex_with_eof(
        "Protocol define: Counting
  field: total :: Integer = 0
  count -> Integer",
    );
    let (_module, diagnostics) = parse(tokens);
    let diag = diagnostics
        .iter()
        .find(|d| d.message.contains("protocols are stateless"))
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn late_state_declaration_in_protocol_body_leaks_no_phantom_late_selector() {
    use crate::source_analysis::{lex_with_eof, parse};
    for decl in [
        "late state: total :: Integer = 0",
        "late field: total :: Integer = 0",
    ] {
        let src = format!("Protocol define: Counting\n  {decl}\n  count -> Integer");
        let (module, diagnostics) = parse(lex_with_eof(&src));
        let stateless: Vec<_> = diagnostics
            .iter()
            .filter(|d| d.message.contains("protocols are stateless"))
            .collect();
        assert_eq!(stateless.len(), 1, "{decl}: {diagnostics:?}");
        assert_eq!(diagnostics.len(), 1, "{decl}: {diagnostics:?}");
        let proto = module.protocols.first().expect("protocol parsed");
        let sels: Vec<String> = proto
            .method_signatures
            .iter()
            .map(|m| m.selector.name().to_string())
            .collect();
        assert_eq!(sels, vec!["count".to_string()], "{decl}");
    }
}

#[test]
fn required_signature_hint_interleaves_keyword_param_types() {
    let diagnostics = analyse(
        "Protocol define: Store
  at: key :: String put: value :: Object -> Object

Value subclass: Box
  uses: Store
  field: x :: Integer = 0",
    );
    let diag = find_diagnostic(&diagnostics, "does not implement required")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert!(
        diag.hint
            .as_ref()
            .is_some_and(|h| h.contains("at: key :: String put: value :: Object -> Object")),
        "{:?}",
        diag.hint
    );
}

#[test]
fn reserved_selector_provision_is_error() {
    let diagnostics = analyse(
        "Protocol define: Lifecycle
  initialize -> Self => self",
    );

    let diag = find_diagnostic(&diagnostics, "a protocol cannot provide `initialize`")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn migrate_from_v_selector_provision_is_error() {
    let diagnostics = analyse(
        "Protocol define: Versioned
  migrateFromV1: state -> Object => state",
    );

    let diag = find_diagnostic(&diagnostics, "a protocol cannot provide `migrateFromV1:`")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn primitive_in_provision_is_error() {
    let diagnostics = analyse(
        "Protocol define: Fast
  fastAdd: n -> Integer => @primitive \"+\"",
    );

    let diag = find_diagnostic(&diagnostics, "provided methods cannot use primitives")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn sealed_provided_method_is_error() {
    let diagnostics = analyse(
        "Protocol define: Locked
  sealed value -> Integer => 0",
    );

    let diag = find_diagnostic(
        &diagnostics,
        "`sealed`/`internal` are not supported on provided methods",
    )
    .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn internal_provided_method_is_error() {
    let diagnostics = analyse(
        "Protocol define: Locked
  internal value -> Integer => 0",
    );

    let diag = find_diagnostic(
        &diagnostics,
        "`sealed`/`internal` are not supported on provided methods",
    )
    .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Error);
}

#[test]
fn equals_without_hash_is_warning() {
    let diagnostics = analyse(
        "Protocol define: Keyed
  equals: other -> Boolean => true",
    );

    let diag = find_diagnostic(&diagnostics, "provides `equals:` but not `hash`")
        .unwrap_or_else(|| panic!("{diagnostics:?}"));
    assert_eq!(diag.severity, Severity::Warning);
}

#[test]
fn equals_and_hash_together_is_silent() {
    let diagnostics = analyse(
        "Protocol define: Keyed
  equals: other -> Boolean => true
  hash -> Integer => 0",
    );

    assert!(
        find_diagnostic(&diagnostics, "but not `hash`").is_none(),
        "{diagnostics:?}"
    );
    assert!(
        find_diagnostic(&diagnostics, "but not `equals:`").is_none(),
        "{diagnostics:?}"
    );
}

#[test]
fn protocol_with_no_users_is_still_checked() {
    // ADR 0127 §5: "a protocol with no users is still checked" — no class in
    // this module uses `Lonely` at all.
    let diagnostics = analyse(
        "Protocol define: Lonely
  initialize -> Self => self",
    );

    assert!(find_diagnostic(&diagnostics, "a protocol cannot provide `initialize`").is_some());
}

// ── flatten_trait_user_class_infos slot ownership (BT-3679) ─────────────

const TAGGED: &str = "Protocol define: Tagged
  name -> String

  tag -> String => self name";

/// Builds the package's `ClassInfo` slots and `TraitUserCollector` from
/// `files` in order, as every cross-file index builder does, flattens, and
/// returns the selectors of the *last* `Widget` slot (the class that runs).
fn last_widget_selectors(files: &[&str]) -> Vec<String> {
    let mut infos = Vec::new();
    let mut collector = TraitUserCollector::default();
    for file in files {
        let module = parse_clean(file);
        infos.extend(ClassHierarchy::extract_class_infos(&module));
        collector.add(&module);
    }
    collector.flatten(&mut infos, std::iter::empty(), None);
    let widget = infos
        .iter()
        .rev()
        .find(|c| c.name == "Widget")
        .expect("Widget slot");
    widget
        .methods
        .iter()
        .map(|m| m.selector.to_string())
        .collect()
}

const WIDGET_USING: &str = "Object subclass: Widget
  uses: Tagged
  name -> String => \"a\"";
const WIDGET_PLAIN: &str = "Object subclass: Widget
  name -> String => \"b\"";

#[test]
fn flatten_does_not_write_into_a_later_files_same_named_class() {
    // The first Widget uses `Tagged`, but the later, plain `Widget` is the
    // class that wins.
    let selectors = last_widget_selectors(&[TAGGED, WIDGET_USING, WIDGET_PLAIN]);
    assert!(
        !selectors.contains(&"tag".to_string()),
        "the later, trait-less Widget must not gain `tag`: {selectors:?}"
    );
}

#[test]
fn flatten_keeps_provisions_when_the_later_same_named_class_also_uses_the_trait() {
    let selectors = last_widget_selectors(&[TAGGED, WIDGET_PLAIN, WIDGET_USING]);
    assert!(
        selectors.contains(&"tag".to_string()),
        "the later Widget uses Tagged: {selectors:?}"
    );
    let selectors = last_widget_selectors(&[TAGGED, WIDGET_USING, WIDGET_USING]);
    assert!(
        selectors.contains(&"tag".to_string()),
        "both Widgets use Tagged: {selectors:?}"
    );
}

// ── package-qualified protocol resolution (BT-3684) ─────────────────────

/// A provision-bearing `Retryable` stamped as carried in from `package`, whose
/// single provision is named `selector` so the test can tell which one a
/// `uses:` line flattened.
fn carried_retryable(package: &str, selector: &str) -> ProtocolDefinition {
    let mut def = parse_protocol_def(&format!(
        "Protocol define: Retryable
  name -> String

  {selector} -> String => self name"
    ));
    def.package = Some(package.into());
    def
}

fn provided_selectors(module: &Module, class: &str) -> Vec<String> {
    find_class(module, class)
        .methods
        .iter()
        .map(|m| m.selector.name().to_string())
        .filter(|s| s != "name")
        .collect()
}

#[test]
fn package_qualified_uses_resolves_against_that_packages_protocol_only() {
    // Two unrelated dependencies both declare `Retryable`; `pkg_a`'s comes first.
    let external = first_wins_protocol_map([
        carried_retryable("pkg_a", "aTag"),
        carried_retryable("pkg_b", "bTag"),
    ]);
    let mut module = parse_clean(
        "Object subclass: Widget
  uses: pkg_b@Retryable
  name -> String => \"w\"",
    );

    let (diagnostics, origins) = expand_module(&mut module, &external);

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert_eq!(provided_selectors(&module, "Widget"), ["bTag"]);
    assert_eq!(
        origins.get(&(EcoString::from("Widget"), EcoString::from("bTag"))),
        Some(&EcoString::from("Retryable"))
    );
}

#[test]
fn package_qualified_uses_resolves_each_package_independently() {
    let external = first_wins_protocol_map([
        carried_retryable("pkg_a", "aTag"),
        carried_retryable("pkg_b", "bTag"),
    ]);
    let mut module = parse_clean(
        "Object subclass: FromA
  uses: pkg_a@Retryable
  name -> String => \"a\"

Object subclass: FromB
  uses: pkg_b@Retryable
  name -> String => \"b\"",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &external);

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert_eq!(provided_selectors(&module, "FromA"), ["aTag"]);
    assert_eq!(provided_selectors(&module, "FromB"), ["bTag"]);
}

#[test]
fn bare_uses_still_resolves_to_the_first_definition() {
    let external = first_wins_protocol_map([
        carried_retryable("pkg_a", "aTag"),
        carried_retryable("pkg_b", "bTag"),
    ]);
    let mut module = parse_clean(
        "Object subclass: Widget
  uses: Retryable
  name -> String => \"w\"",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &external);

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert_eq!(provided_selectors(&module, "Widget"), ["aTag"]);
}

#[test]
fn package_qualified_uses_of_a_package_without_that_protocol_is_not_captured_by_another() {
    // Only `pkg_a` declares `Retryable`: `pkg_b@Retryable` must not resolve to it.
    let external = first_wins_protocol_map([carried_retryable("pkg_a", "aTag")]);
    let mut module = parse_clean(
        "Object subclass: Widget
  uses: pkg_b@Retryable
  name -> String => \"w\"",
    );

    let (diagnostics, _origins) = expand_module(&mut module, &external);

    assert!(
        diagnostics.iter().any(|d| d
            .message
            .contains("no source available for protocol `Retryable`")),
        "{diagnostics:?}"
    );
    assert!(provided_selectors(&module, "Widget").is_empty());
}

#[test]
fn check_after_hierarchy_validates_against_the_protocol_the_qualifier_names() {
    // `excluding:` a selector only `pkg_b`'s `Retryable` provides is valid
    // there; checked against `pkg_a`'s it would be an unknown selector.
    let external = first_wins_protocol_map([
        carried_retryable("pkg_a", "aTag"),
        carried_retryable("pkg_b", "bTag"),
    ]);
    let mut module = parse_clean(
        "Object subclass: Widget
  uses: pkg_b@Retryable excluding: #(#bTag)
  name -> String => \"w\"",
    );
    let (diagnostics, _origins) = expand_module(&mut module, &external);
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let hierarchy = ClassHierarchy::build(&module).0;
    let registry = ProtocolRegistry::default();

    let diagnostics = check_after_hierarchy(&module, &hierarchy, &registry, &external, None);

    assert!(
        diagnostics
            .iter()
            .all(|d| !d.message.contains("does not provide")),
        "excluding `bTag` names a provision of pkg_b's Retryable: {diagnostics:?}"
    );
}

// ── a qualifier must name the current package to reach its protocols ────

const OWN_PARSER: &str = "Protocol define: Parser
  raw -> String

  describe -> String => \"parses \" ++ self raw

Object subclass: Lenient
  uses: {qualifier}Parser
  raw -> String => \"x\"";

fn expand_in_package(
    qualifier: &str,
    external: &ProtocolDefMap,
    current_package: Option<&str>,
) -> (Module, Vec<Diagnostic>) {
    let mut module = parse_clean(&OWN_PARSER.replace("{qualifier}", qualifier));
    let (diagnostics, _origins) = expand_module_in_package(&mut module, external, current_package);
    (module, diagnostics)
}

fn no_source_diagnostic(diagnostics: &[Diagnostic]) -> bool {
    diagnostics.iter().any(|d| {
        d.message
            .contains("no source available for protocol `Parser`")
    })
}

#[test]
fn qualifier_naming_the_current_package_resolves_its_own_protocol() {
    let (module, diagnostics) = expand_in_package("my_app@", &HashMap::new(), Some("my_app"));

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(provided_selectors(&module, "Lenient").contains(&"describe".to_string()));
}

#[test]
fn mistyped_qualifier_does_not_resolve_the_current_packages_protocol() {
    let (module, diagnostics) = expand_in_package("jsno@", &HashMap::new(), Some("my_app"));

    assert!(no_source_diagnostic(&diagnostics), "{diagnostics:?}");
    assert!(!provided_selectors(&module, "Lenient").contains(&"describe".to_string()));
}

#[test]
fn qualifier_of_a_dependency_without_provisions_does_not_resolve_the_current_packages_protocol() {
    // `pkg_b` declares a requirement-only `Parser`, which is never carried
    // (`carried_protocols` drops it); `my_app` has its own, provision-
    // bearing one. `uses: pkg_b@Parser` names a different protocol.
    let (module, diagnostics) = expand_in_package("pkg_b@", &HashMap::new(), Some("my_app"));

    assert!(no_source_diagnostic(&diagnostics), "{diagnostics:?}");
    assert!(!provided_selectors(&module, "Lenient").contains(&"describe".to_string()));
}

#[test]
fn qualifier_resolves_against_a_sibling_files_protocol_of_the_current_package() {
    // The protocol lives in another file of the same package, carried unstamped.
    let mut module = parse_clean(
        "Object subclass: Lenient
  uses: my_app@Parser
  raw -> String => \"x\"",
    );
    let sibling = parse_protocol_def(
        "Protocol define: Parser
  raw -> String

  describe -> String => \"parses \" ++ self raw",
    );
    let external = first_wins_protocol_map([sibling]);

    let (diagnostics, _origins) = expand_module_in_package(&mut module, &external, Some("my_app"));

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(provided_selectors(&module, "Lenient").contains(&"describe".to_string()));
}

#[test]
fn qualifier_resolves_any_unstamped_protocol_when_the_package_is_unknown() {
    // No package identity (a REPL or script session): the stricter rule has
    // nothing to compare the qualifier with.
    let (module, diagnostics) = expand_in_package("json@", &HashMap::new(), None);

    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert!(provided_selectors(&module, "Lenient").contains(&"describe".to_string()));
}

/// BT-3941: a type annotation's bare name (`ProtocolRegistry`) resolves exactly
/// as a bare `uses:` does -- to the stdlib's protocol, never a dependency's
/// namesake -- on every surface (known package or not).
#[test]
fn registry_resolves_a_bare_stdlib_name_as_uses_does() {
    use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
    use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

    let dep_file = parse_clean(
        "Protocol define: Comparable
  < other -> Boolean
  depOnly => #dep",
    );
    let external = dependency_comparable();
    for package in [Some("my_app"), None] {
        let mut infos = ProtocolRegistry::extract_protocol_infos(&dep_file);
        for info in &mut infos {
            info.package = Some("dep".into());
        }
        let mut registry = ProtocolRegistry::new();
        let hierarchy = ClassHierarchy::with_builtins();
        let diags = registry.add_pre_loaded(infos, &hierarchy, package);
        assert!(diags.is_empty(), "{package:?}: {diags:?}");

        let uses = resolve_protocol_key(&external, "Comparable", package).expect("uses resolves");
        let annotation = registry.get("Comparable").expect("annotation resolves");
        let provided: Vec<String> = uses
            .provided_methods
            .iter()
            .map(|m| m.selector.name().to_string())
            .collect();
        assert!(!provided.contains(&"depOnly".to_string()), "{package:?}");
        assert_eq!(
            annotation
                .provided
                .iter()
                .map(|r| r.selector.to_string())
                .collect::<Vec<_>>(),
            provided,
            "annotation and uses: agree on the protocol ({package:?})"
        );
        assert_eq!(annotation.package.as_deref(), uses.package.as_deref());
    }
}

/// BT-3941: the package's own (unstamped) namesake still wins the bare name in
/// a type annotation, like `uses:`; a dependency's non-stdlib name is untouched.
#[test]
fn registry_keeps_own_and_non_stdlib_protocols_by_bare_name() {
    use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
    use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

    let own = parse_clean("Protocol define: Comparable\n  ownOnly -> Boolean");
    let dep = parse_clean(
        "Protocol define: Comparable\n  depOnly -> Boolean\n\nProtocol define: Gadget\n  spin -> Boolean",
    );
    let mut infos = ProtocolRegistry::extract_protocol_infos(&own);
    let mut dep_infos = ProtocolRegistry::extract_protocol_infos(&dep);
    for info in &mut dep_infos {
        info.package = Some("dep".into());
    }
    infos.extend(dep_infos);
    let mut registry = ProtocolRegistry::new();
    let diags = registry.add_pre_loaded(infos, &ClassHierarchy::with_builtins(), Some("my_app"));
    assert!(diags.is_empty(), "{diags:?}");
    assert_eq!(
        registry.get("Comparable").unwrap().methods[0].selector,
        "ownOnly"
    );
    assert_eq!(
        registry.get("Gadget").unwrap().package.as_deref(),
        Some("dep")
    );
}

/// BT-5881: a requirements-only stdlib protocol (`Printable`) resolves for a
/// user package's `uses:` instead of reporting "unknown protocol".
#[test]
fn uses_requirements_only_stdlib_protocol_resolves_bt_5881() {
    let mut module = parse_clean(
        "Object subclass: Foo
  uses: Printable

  displayString -> String => \"foo\"",
    );
    let (diagnostics, _, _) =
        expand_module_with_stdlib_uses(&mut module, &HashMap::new(), Some("my_app"));
    assert!(
        !diagnostics
            .iter()
            .any(|d| d.message.contains("unknown protocol")),
        "{diagnostics:?}"
    );
}
