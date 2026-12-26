// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use std::sync::Arc;

use super::*;
use crate::semantic_analysis::type_checker::native_types::parse_specs_line;
use crate::semantic_analysis::{AnalysisContext, PackageContext, analyse_full};
use crate::test_helpers::test_support::parse_ok;

/// The messages of the lint over `src`, with other files' classes and a native
/// module `lab` in view.
fn found_beside(others: &[&str], src: &str) -> Vec<Diagnostic> {
    let mut native = NativeTypeRegistry::new();
    parse_specs_line(
        r#"beamtalk-specs-module:lab:[#{arity => 1,export_only => true,name => <<"open">>,process_calls => [<<"ets:new/2">>]},#{arity => 1,export_only => true,name => <<"new">>,process_calls => [<<"ets:new/2">>]},#{arity => 1,export_only => true,name => <<"temp">>},#{arity => 1,export_only => true,name => <<"close">>,process_calls => [<<"ets:delete/1">>]},#{arity => 1,export_only => true,name => <<"pure">>}]"#,
        &mut native,
    )
    .unwrap();
    let infos: Vec<ClassInfo> = others
        .iter()
        .flat_map(|other| ClassHierarchy::extract_class_infos(&parse_ok(other)))
        .collect();
    let package = PackageContext::new().with_classes(infos);
    let context = AnalysisContext::default()
        .with_package(&package)
        .with_native_type_registry(Some(Arc::new(native)));
    analyse_full(&parse_ok(src), context)
        .result
        .diagnostics
        .into_iter()
        .filter(|d| d.category == Some(DiagnosticCategory::ClassMethodProcessResource))
        .collect()
}

fn found(src: &str) -> Vec<Diagnostic> {
    found_beside(&[], src)
}

/// One finding, whose message has every one of `parts`.
fn assert_reported(src: &str, parts: &[&str]) {
    let diags = found(src);
    assert_eq!(diags.len(), 1, "{src}\n{diags:?}");
    for part in parts {
        assert!(diags[0].message.contains(part), "{part}: {diags:?}");
    }
}

fn assert_silent(src: &str) {
    let diags = found(src);
    assert!(diags.is_empty(), "{src}\n{diags:?}");
}

const TABLE: &str = "(Erlang ets) new: #t with: #()";

#[test]
fn each_constructor_selector_is_checked() {
    for head in ["new", "new: x", "startLink", "startLink: x"] {
        assert_reported(
            &format!("Object subclass: Lab\n  class {head} => {TABLE}\n"),
            &["`ets:new/2`", "end with the caller"],
        );
    }
}

#[test]
fn the_message_says_why_and_the_hint_what_to_do() {
    let diags = found(&format!("Object subclass: Lab\n  class new => {TABLE}\n"));
    let message = &diags[0].message;
    assert!(
        message.contains("constructor `Lab class>>new`"),
        "{message}"
    );
    assert!(!message.contains("through"), "{message}");
    assert!(
        diags[0]
            .hint
            .as_deref()
            .unwrap()
            .contains("Actor's `initialize`")
    );
}

#[test]
fn an_ordinary_class_method_is_not_followed() {
    assert_silent(
        "Object subclass: Lab\n  class make => self new open\n  class table => Ets private: #set\n  open => (Erlang ets) new: #t with: #()\n",
    );
}

#[test]
fn ets_constructors_are_reported() {
    for send in [
        "Ets new: #t type: #set",
        "Ets private: #set",
        "Ets protected: #set",
        "Ets newOrExisting: #t type: #set",
    ] {
        assert_reported(
            &format!("Object subclass: Lab\n  class new => {send}\n"),
            &["calls `Ets "],
        );
    }
    assert_silent("Object subclass: Lab\n  class new => Ets named: #t\n");
    assert_silent("Object subclass: Lab\n  class new => Ets exists: #t\n");
}

#[test]
fn helpers_of_the_same_class_are_followed() {
    let through = ["(through `ets:new/2`)"];
    // Instance side, over two methods.
    assert_reported(
        &format!(
            "Object subclass: Lab\n  class new => super new open\n  open => self make\n  make => {TABLE}\n"
        ),
        &["`Lab>>open`", through[0]],
    );
    // A local whose type is known.
    assert_reported(
        &format!(
            "Object subclass: Lab\n  class new =>\n    lab := super new\n    lab open\n    lab\n  open => {TABLE}\n"
        ),
        &["`Lab>>open`"],
    );
    // The class side: the helper itself is reported too, as any class method.
    let diags = found(&format!(
        "Object subclass: Lab\n  class new => self make\n  class make => {TABLE}\n"
    ));
    assert_eq!(diags.len(), 2, "{diags:?}");
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("`Lab class>>make`"))
    );
}

#[test]
fn a_recursive_helper_ends() {
    assert_silent(
        "Object subclass: Lab\n  class new: x => super new count: x\n  count: x => self count: x\n",
    );
}

#[test]
fn a_helper_of_another_file_is_followed() {
    let helper = format!("Object subclass: Helper\n  open => self make\n  make => {TABLE}\n");
    let diags = found_beside(
        &[&helper],
        "Object subclass: Lab\n  class new => Helper new open\n",
    );
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(diags[0].message.contains("`Helper>>open`"), "{diags:?}");
    let inherited = found_beside(
        &[&helper],
        "Helper subclass: Lab\n  class new => super new open\n",
    );
    assert_eq!(inherited.len(), 1, "{inherited:?}");
}

#[test]
fn a_helper_that_another_class_overrides_is_not_decided() {
    let helper = format!("Object subclass: Helper\n  open => {TABLE}\n");
    let diags = found_beside(
        &[&helper, "Helper subclass: Other\n  open => nil\n"],
        "Object subclass: Lab\n  class new: h :: Helper => h open\n",
    );
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn a_method_of_an_actor_runs_in_the_actor() {
    let actor = format!("Actor subclass: Owner\n  open => {TABLE}\n");
    let diags = found_beside(
        &[&actor],
        "Object subclass: Lab\n  class new => Owner spawn open\n",
    );
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn a_receiver_of_unknown_type_is_not_decided() {
    assert_silent(&format!(
        "Object subclass: Lab\n  class new: x => x open\n  open => {TABLE}\n"
    ));
}

#[test]
fn native_functions_are_followed() {
    assert_reported(
        "Object subclass: Lab\n  class new: x => (Erlang lab) open: x\n",
        &["`lab:open/1`", "(through `ets:new/2`)"],
    );
    assert_silent("Object subclass: Lab\n  class new: x => (Erlang lab) pure: x\n");
    // Through a helper of the class.
    assert_reported(
        "Object subclass: Lab\n  class new: x => super new open: x\n  open: x => (Erlang lab) open: x\n",
        &["`Lab>>open:`"],
    );
}

#[test]
fn a_block_that_may_run_elsewhere_is_left_out() {
    assert_silent(&format!(
        "Object subclass: Lab\n  class new => [{TABLE}] fork\n"
    ));
    assert_silent(&format!(
        "Object subclass: Lab\n  class new => self keep: [{TABLE}]\n  class keep: b => b\n"
    ));
    assert_reported(
        &format!("Object subclass: Lab\n  class new: x => x == 1 ifTrue: [{TABLE}]\n"),
        &["`ets:new/2`"],
    );
    assert_reported(
        &format!("Object subclass: Lab\n  class new: xs => xs do: [:x | {TABLE}]\n"),
        &["`ets:new/2`"],
    );
}

#[test]
fn a_resource_that_is_given_up_again_is_silent() {
    assert_silent(
        "Object subclass: Lab\n  class new =>\n    t := (Erlang ets) new: #t with: #()\n    (Erlang ets) delete: t\n    super new\n",
    );
    assert_silent(
        "Object subclass: Lab\n  class new =>\n    t := Ets private: #set\n    t delete\n    super new\n",
    );
    assert_silent("Object subclass: Lab\n  class new: x => (Erlang lab) temp: x\n");
    // `ets:delete/2` deletes a key.
    assert_reported(
        "Object subclass: Lab\n  class new =>\n    t := (Erlang ets) new: #t with: #()\n    (Erlang ets) delete: t with: #k\n    super new\n",
        &["`ets:new/2`"],
    );
}

#[test]
fn start_link_links_its_caller_on_purpose() {
    let link = "Object subclass: Lab\n  class HEAD => (Erlang erlang) spawn_link: [nil]\n";
    assert_silent(&link.replace("HEAD", "startLink"));
    assert_reported(&link.replace("HEAD", "new"), &["`erlang:spawn_link/1`"]);
    let own_pid = "Object subclass: Lab\n  class HEAD => Erlang erlang self\n";
    assert_silent(&own_pid.replace("HEAD", "startLink"));
    assert_reported(
        &own_pid.replace("HEAD", "new"),
        &["`erlang:self/0`", "act on the caller"],
    );
}

#[test]
fn a_standalone_constructor_is_checked() {
    assert_reported(
        &format!("Object subclass: Lab\n\nLab class >> new => {TABLE}\n"),
        &["`Lab class>>new`"],
    );
}

#[test]
fn a_class_publishes_what_creates_or_gives_up() {
    let module = parse_ok(&format!(
        "Object subclass: Lab\n  class make => self new open\n  open => {TABLE}\n  size => 1\n  timed => (Erlang timer) cancel: nil\n  brief =>\n    self open\n    (Erlang ets) delete: nil\n"
    ));
    let published: Vec<String> = resource_methods_of(&module.classes[0])
        .iter()
        .map(|m| {
            format!(
                "{} {} {:?} {:?}",
                m.is_class_side, m.selector, m.calls, m.through
            )
        })
        .collect();
    assert_eq!(
        published,
        [
            r#"false open ["ets:new/2"] []"#,
            r#"false timed ["timer:cancel/1"] []"#,
            r#"true make ["ets:new/2"] [(false, "open")]"#,
        ]
    );
}

#[test]
fn an_overridden_hook_of_a_helper_is_not_decided() {
    let helper = format!(
        "Object subclass: Helper\n  open => self make\n  make => {TABLE}\n  class open => self make\n  class make => {TABLE}\n"
    );
    let plain = "Helper subclass: Plain\n  make => nil\n  class make => nil\n";
    for (send, count) in [
        ("Plain new open", 0),
        ("Plain open", 0),
        // A `Helper` in a variable may be a `Plain`.
        ("Helper new open", 0),
        // The class is named, so no subclass can answer.
        ("Helper open", 1),
    ] {
        let diags = found_beside(
            &[&helper, plain],
            &format!("Object subclass: Lab\n  class new => {send}\n"),
        );
        assert_eq!(diags.len(), count, "{send}: {diags:?}");
    }
}

#[test]
fn a_helper_reached_through_super_is_followed() {
    let helper = format!("Object subclass: Helper\n  class make => {TABLE}\n");
    let diags = found_beside(
        &[&helper],
        "Helper subclass: Lab\n  class make => nil\n  class new => super make\n",
    );
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("`Helper class>>make`"),
        "{diags:?}"
    );
}

#[test]
fn a_standalone_helper_is_followed() {
    assert_reported(
        &format!("Object subclass: Lab\n  class new => super new open\n\nLab >> open => {TABLE}\n"),
        &["`Lab>>open`"],
    );
}

#[test]
fn a_method_that_cleans_up_hides_nothing_of_another() {
    // `temp:` deletes its own table, not the one of `open:`.
    assert_reported(
        "Object subclass: Lab\n  class new: x =>\n    (Erlang lab) temp: x\n    (Erlang lab) open: x\n",
        &["`lab:open/1`"],
    );
    assert_reported(
        "Object subclass: Lab\n  class new: x => super new both: x\n  both: x =>\n    self temp\n    (Erlang lab) open: x\n  temp =>\n    t := (Erlang ets) new: #t with: #()\n    (Erlang ets) delete: t\n",
        &["`Lab>>both:`"],
    );
}

#[test]
fn a_helper_that_gives_up_is_followed_too() {
    assert_silent(&format!(
        "Object subclass: Lab\n  class new =>\n    lab := super new\n    t := lab open\n    lab close: t\n    lab\n  open => {TABLE}\n  close: t => (Erlang ets) delete: t\n"
    ));
}

#[test]
fn a_cycle_of_helpers_is_followed() {
    assert_reported(
        &format!(
            "Object subclass: Lab\n  class new: x => super new ping: x\n  ping: x => self pong: x\n  pong: x =>\n    x ifTrue: [self ping: x]\n    {TABLE}\n"
        ),
        &["`Lab>>ping:`"],
    );
}

#[test]
fn a_native_function_that_gives_up_counts() {
    assert_silent(
        "Object subclass: Lab\n  class new: x =>\n    t := (Erlang lab) open: x\n    (Erlang lab) close: t\n",
    );
}

#[test]
fn only_a_delete_that_can_reach_a_table_gives_it_up() {
    let make = "Ets new: #t type: #set";
    let head = "Object subclass: Lab\n  class delete => nil\n";
    for delete in ["counter delete", "self delete", "Lab delete"] {
        let src =
            format!("{head}  class new: counter :: AtomicCounter =>\n    {delete}\n    {make}\n");
        assert_reported(&src, &["`Ets new:type:`"]);
    }
    for param in ["t", "t :: Ets", "t :: Object", "t :: Deletable"] {
        assert_silent(&format!(
            "Protocol define: Deletable\n  delete -> Object\n\n{head}  class new: {param} =>\n    {make}\n    t delete\n"
        ));
    }
}

#[test]
fn a_helper_named_delete_is_followed() {
    assert_reported(
        &format!("Object subclass: Lab\n  class new => super new delete\n  delete => {TABLE}\n"),
        &["`Lab>>delete`"],
    );
    // In a helper, `self delete` is a method of the class, not of a table.
    assert_reported(
        &format!(
            "Object subclass: Lab\n  class new => super new open\n  open =>\n    self delete\n    {TABLE}\n  delete => nil\n"
        ),
        &["`Lab>>open`"],
    );
}

#[test]
fn a_delete_in_a_helper_is_judged_like_one_in_the_constructor() {
    let make = "Ets new: #t type: #set";
    let open = |param: &str| {
        format!(
            "Object subclass: Lab\n  class new: c => super new open: c\n  open: {param} =>\n    c delete\n    {make}\n"
        )
    };
    assert_reported(&open("c :: AtomicCounter"), &["`Lab>>open:`"]);
    assert_silent(&open("c"));
    // `self new delete` runs the class's own `delete`.
    assert_reported(
        &format!(
            "Object subclass: Lab\n  class startLink => self make\n  class make => self new delete\n  delete => {make}\n"
        ),
        &["`Lab class>>make`"],
    );
}

#[test]
fn methods_that_call_each_other_are_judged_as_one() {
    let class = |pong: &str| {
        format!(
            "Object subclass: Lab\n  class new: x => super new run: x\n  run: x => self ping: x\n  ping: x =>\n    {TABLE}\n    self pong: x\n  pong: x =>\n    {pong}\n    self ping: x\n"
        )
    };
    assert_silent(&class("(Erlang ets) delete: x"));
    assert_reported(&class("x"), &["`Lab>>run:`"]);
}

/// BT-7218: directives above `self delegate` leave the finding on the delegation,
/// where they suppress it; one that matches nothing is still stale.
#[test]
fn an_expect_above_a_delegation_suppresses_the_finding() {
    use crate::compilation::diagnostics_policy::apply_expect_directives;
    let after = |above: &str| {
        let src = format!(
            "Object subclass: Lab native: lab\n  class new: x -> Lab =>\n{above}    self delegate\n"
        );
        let mut diags = found(&src);
        assert_eq!(diags.len(), 1, "{src}\n{diags:?}");
        apply_expect_directives(&parse_ok(&src), &mut diags);
        diags
    };
    let expect = "    @expect class_method_process_resource \"why\"\n";
    assert_eq!(after("").len(), 1);
    assert!(after(expect).is_empty(), "{:?}", after(expect));

    for above in [
        format!("{expect}    @expect type\n"),
        format!("    @expect type\n{expect}"),
    ] {
        let left = after(&above);
        assert_eq!(left.len(), 1, "{left:?}");
        assert!(
            left[0].message.starts_with("stale @expect type"),
            "{left:?}"
        );
    }
}
