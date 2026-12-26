// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which fixtures a run of one test file loads (BT-7209).
//!
//! **DDD Context:** CLI / Test System
//!
//! Loading a module costs the node about 6 ms, so one file of `stdlib/test`
//! spent 6 s on a thousand fixtures of which it used one or two.
//!
//! # The rule
//!
//! Compiled code reaches a class by a name written in it, or by asking the
//! runtime which classes there are. So a test file needs the fixtures that
//! declare a name it writes, and the fixtures those need in turn. A name counts
//! wherever it is written outside a comment: as a class, superclass, protocol
//! or type, but also in a symbol or a string (`#'bt@counter'`), which is why
//! this reads the lexer's tokens and not the references the compiler resolves.
//! An ordinary word that happens to be a fixture's name loads one too many,
//! which changes nothing.
//!
//! **Every fixture is loaded, as in a run of a directory, when that does not
//! settle it:**
//!
//! * the test file, or a fixture it needs, writes a word of [`ASKS_RUNTIME`]
//!   or calls into the runtime's own modules ([`RUNTIME_MODULE_PREFIX`]);
//! * the test file has a `// @load` directive;
//! * the run has a package: its code, its dependencies' and its native modules
//!   are loaded too, and this does not read them.

use std::collections::{HashMap, HashSet};

use beamtalk_core::ast::Module;
use beamtalk_core::source_analysis::lex_with_eof;

/// Words that ask the runtime about classes the asking code does not name.
///
/// A new way to list, find or change classes belongs here: a selector, or a
/// class of the standard library that uses one
/// (`stdlib_classes_that_ask_the_runtime_are_listed` checks the latter).
const ASKS_RUNTIME: &[&str] = &[
    // Classes whose answers depend on what is loaded.
    "AnnouncementNavigation",
    "Beamtalk",
    "BindingsView",
    "ClassBuilder",
    "MethodSourceScan",
    "Package",
    "Program",
    "SelectorAudit",
    "Session",
    "System",
    "SystemNavigation",
    "TestRunner",
    "Workspace",
    "XrefIndex",
    // Selectors that list or find classes and protocols.
    "allClasses",
    "allProtocols",
    "allSubclasses",
    "classBuilder",
    "classNamed",
    "conformingClasses",
    "package",
    "protocols",
    "subclasses",
    "usersOf",
    // Selectors that change a class, which its subclasses and users have a say in.
    "compile",
    "precheckCompile",
    "reload",
    "removeFromSystem",
    "removeSelector",
    "renameSelector",
    "renameTo",
    "tryCompile",
    // Erlang's own: the `code` module, `erlang:loaded/0`.
    "code",
    "loaded",
    "module_loaded",
];

/// The runtime's Erlang modules, any of which may read its class tables.
const RUNTIME_MODULE_PREFIX: &str = "beamtalk_";

/// The words `source` writes outside its comments. A word with an `@` counts
/// whole (`bt@counter`, a module) and in its parts (`pkg@Counter`, a class).
fn written_words(source: &str) -> HashSet<&str> {
    let mut words = HashSet::new();
    for token in lex_with_eof(source) {
        let span = token.span();
        let text = source
            .get(span.start() as usize..span.end() as usize)
            .unwrap_or_default();
        for word in text.split(|c: char| !(c.is_alphanumeric() || c == '_' || c == '@')) {
            words.insert(word);
            words.extend(word.split('@'));
        }
    }
    words
}

fn asks_runtime(words: &HashSet<&str>) -> bool {
    ASKS_RUNTIME.iter().any(|word| words.contains(word))
        || words
            .iter()
            .any(|word| word.starts_with(RUNTIME_MODULE_PREFIX))
}

/// The fixtures of a run, by what they declare.
#[derive(Default)]
pub(super) struct FixtureNames<'a> {
    /// Module name → source.
    sources: HashMap<&'a str, &'a str>,
    /// Class, protocol, alias or module name → the modules declaring it.
    declared_in: HashMap<String, Vec<&'a str>>,
}

impl<'a> FixtureNames<'a> {
    pub(super) fn add(&mut self, module_name: &'a str, source: &'a str, ast: &Module) {
        self.sources.insert(module_name, source);
        let classes = ast.classes.iter().map(|class| &class.name);
        let protocols = ast.protocols.iter().map(|protocol| &protocol.name);
        let aliases = ast.type_aliases.iter().map(|alias| &alias.name);
        for name in classes
            .chain(protocols)
            .chain(aliases)
            .map(|name| name.name.as_str())
            .chain([module_name])
        {
            self.declared_in
                .entry(name.to_string())
                .or_default()
                .push(module_name);
        }
    }

    /// The modules of the fixtures that `tests` (the sources of the test file
    /// and of the base classes it inherits from) need, or `None` for all of
    /// them. See the module documentation for the rule.
    pub(super) fn needed_by(&self, tests: &[String]) -> Option<HashSet<String>> {
        let mut needed: HashSet<&str> = HashSet::new();
        let mut unread: Vec<&str> = tests.iter().map(String::as_str).collect();
        while let Some(source) = unread.pop() {
            let words = written_words(source);
            if asks_runtime(&words) {
                return None;
            }
            for module in words
                .iter()
                .filter_map(|word| self.declared_in.get(*word))
                .flatten()
            {
                if needed.insert(module) {
                    unread.push(self.sources[module]);
                }
            }
        }
        Some(needed.into_iter().map(str::to_string).collect())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::source_analysis::parse;

    /// What `test` needs of `fixtures`, sorted; `None` for all of them.
    fn needed(fixtures: &[(&str, &str)], test: &str) -> Option<Vec<String>> {
        let mut names = FixtureNames::default();
        for (module, source) in fixtures {
            let (ast, _) = parse(lex_with_eof(source));
            names.add(module, source, &ast);
        }
        let mut modules: Vec<String> = names.needed_by(&[test.to_string()])?.into_iter().collect();
        modules.sort();
        Some(modules)
    }

    const FIXTURES: &[(&str, &str)] = &[
        ("bt@base", "Object subclass: Base\n  one => 1\n"),
        (
            "bt@child",
            "Base subclass: Child\n  uses: Named\n  two => 2\n",
        ),
        ("bt@named", "Protocol define: Named\n  name -> String\n"),
        ("bt@size", "type Size = #small | #large\n"),
        ("bt@maker", "Object subclass: Maker\n  make => Child new\n"),
        ("bt@other", "Object subclass: Other\n  // Base\n  x => 1\n"),
        (
            "bt@lister",
            "Object subclass: Lister\n  all => Object allSubclasses\n",
        ),
    ];

    fn test_of(body: &str) -> String {
        format!("TestCase subclass: ATest\n  testIt => {body}\n")
    }

    #[test]
    fn a_file_needs_what_it_names_and_what_that_names() {
        let modules = |body: &str| needed(FIXTURES, &test_of(body)).expect("not all fixtures");

        assert_eq!(modules("42"), Vec::<String>::new());
        assert_eq!(modules("Base new one"), ["bt@base"]);
        // Its superclass and the protocol it uses.
        assert_eq!(modules("Child new"), ["bt@base", "bt@child", "bt@named"]);
        // A class named only in a method body of a fixture.
        assert_eq!(
            modules("Maker new make"),
            ["bt@base", "bt@child", "bt@maker", "bt@named"]
        );
        assert_eq!(modules("[:s :: Size | s]"), ["bt@size"]);
    }

    #[test]
    fn a_name_counts_in_a_symbol_and_a_string_but_not_in_a_comment() {
        let modules = |body: &str| needed(FIXTURES, &test_of(body)).expect("not all fixtures");

        assert_eq!(modules("self lookUp: #Base"), ["bt@base"]);
        assert_eq!(modules("self run: #'bt@base'"), ["bt@base"]);
        assert_eq!(modules("self run: \"x := Base new\""), ["bt@base"]);
        assert_eq!(modules("\"a {Base new one} b\""), ["bt@base"]);
        assert_eq!(modules("Other new x"), ["bt@other"]);
    }

    #[test]
    fn asking_the_runtime_needs_every_fixture() {
        for body in [
            "Beamtalk classNamed: name",
            "Base subclasses",
            "Base perform: #allSubclasses",
            "Base removeFromSystem",
            "Erlang beamtalk_class_registry all_classes",
            "Erlang erlang apply: #beamtalk_class_registry function: #f args: #()",
            // Through a fixture.
            "Lister new all",
        ] {
            assert_eq!(needed(FIXTURES, &test_of(body)), None, "{body}");
        }
    }

    /// `ASKS_RUNTIME` covers the `.bt` source of the standard library: a class
    /// of it that writes one of the words is listed itself, or listed by the
    /// selectors through which a caller reaches it. This does not read the
    /// Erlang behind primitives and native classes: a new one that reads the
    /// class tables is listed by hand.
    #[test]
    fn stdlib_classes_that_ask_the_runtime_are_listed() {
        const LISTED_BY_SELECTOR: &[&str] = &["Behaviour", "Class", "Metaclass", "Protocol"];
        let src = camino::Utf8Path::new(env!("CARGO_MANIFEST_DIR")).join("../../stdlib/src");
        let files = beamtalk_core::file_walker::FileWalker::source_files()
            .walk(&src)
            .unwrap();
        assert!(files.len() > 100, "{src} holds the standard library");
        let mut unlisted = Vec::new();
        for file in files {
            let source = std::fs::read_to_string(&file).unwrap();
            let words = written_words(&source);
            let asks: Vec<&str> = ASKS_RUNTIME
                .iter()
                .copied()
                .filter(|word| words.contains(word))
                .collect();
            let (ast, _) = parse(lex_with_eof(&source));
            for class in &ast.classes {
                let name = class.name.name.as_str();
                if !asks.is_empty()
                    && !ASKS_RUNTIME.contains(&name)
                    && !LISTED_BY_SELECTOR.contains(&name)
                {
                    unlisted.push(format!("{name}: {asks:?}"));
                }
            }
        }
        assert!(unlisted.is_empty(), "{unlisted:#?}");
    }
}
