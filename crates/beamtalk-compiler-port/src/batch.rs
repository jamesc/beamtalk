// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The new interfaces of the files that one project load compiles (BT-7240).
//!
//! **DDD Context:** Compilation
//!
//! A load compiles its files one after another, and a request's classes are those of the live
//! image. So a file was checked against the *old* version of every file that comes after it: a
//! method that the other file adds was "not understood", and a class that becomes a `Value` still
//! refused `new`. `beamtalk build` reads the interfaces of all files before it compiles the first
//! one. So does this module, with the same [`scan_source`]: the load sends its files once
//! ([`begin`]), and each `compile` request of its `project_batch` then sees their new classes and
//! protocols in place of the image's ([`overlay`]), whether they are loaded yet or not.
//!
//! What the image has stays in two cases:
//!
//! - A superclass that failed to load (`batch_failed`). The code of a subclass fits the superclass
//!   that is loaded: its fields, its constructors. Every other file is checked against the new
//!   version of a file that failed, as the build does, or one error would bring many more.
//! - A protocol of a file that failed or does not parse: a class gets the methods of the protocol
//!   that is loaded.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::{Arc, Mutex, PoisonError};

use beamtalk_core::ast::{Module, ProtocolDefinition};
use beamtalk_core::compilation::{ScannedSource, scan_source};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::semantic_analysis::protocol_registry::{ProtocolInfo, ProtocolRegistry};
use beamtalk_core::semantic_analysis::protocol_source::ProtocolSourceMap;
use beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector;

use crate::handlers::inline_definitions::derive_class_module_name;

/// One file of a load, as the request gives it.
pub(crate) struct SourceFile {
    pub path: String,
    pub source: String,
    /// The module that the load compiles it to, when that is not the one that its class names.
    pub module_name: Option<String>,
    /// That is not the module that its path gives either: that one has another class, such as the
    /// one that the file defined under its old name. An earlier load can still change it.
    pub other_module: bool,
}

struct BatchFile {
    path: String,
    source: String,
    module_name: Option<String>,
    other_module: bool,
    scanned: ScannedSource,
}

struct Batch {
    token: String,
    package: Option<String>,
    files: Vec<BatchFile>,
    /// The interfaces while the files of the key have failed: made once, as most loads have no
    /// failure and the others few.
    interfaces: Option<(BTreeSet<String>, Arc<Interfaces>)>,
}

/// The load that runs. There is one at a time; a request of another one gets the image alone.
static CURRENT: Mutex<Option<Batch>> = Mutex::new(None);

/// What the files of a load declare, with the methods that their classes get from protocols.
#[derive(Default)]
pub(crate) struct Interfaces {
    classes: Vec<BatchClass>,
    protocols: Vec<Arc<ProtocolInfo>>,
    protocol_defs: Vec<ProtocolDefinition>,
    protocol_sources: ProtocolSourceMap,
    /// The place of each file in the order of the load.
    places: HashMap<Arc<str>, usize>,
}

struct BatchClass {
    info: Arc<ClassInfo>,
    module_name: String,
    /// See [`SourceFile::other_module`].
    other_module: bool,
    /// The file that declares it. The files are in the order in which they are loaded.
    path: Arc<str>,
    /// The image keeps the old version of it.
    failed: bool,
}

/// Reads the `files` of the load `token`, all of `package`, for its requests.
pub(crate) fn begin(token: String, package: Option<String>, files: Vec<SourceFile>) {
    let files = files
        .into_iter()
        .map(|file| BatchFile {
            scanned: scan_source(&file.source, package.as_deref()),
            path: file.path,
            source: file.source,
            module_name: file.module_name,
            other_module: file.other_module,
        })
        .collect();
    *CURRENT.lock().unwrap_or_else(PoisonError::into_inner) = Some(Batch {
        token,
        package,
        files,
        interfaces: None,
    });
}

/// Whether [`begin`] was called for the load `token`, and nothing took its place since: then every
/// request of it saw its files.
pub(crate) fn is_known(token: &str) -> bool {
    let current = CURRENT.lock().unwrap_or_else(PoisonError::into_inner);
    current.as_ref().is_some_and(|batch| batch.token == token)
}

/// The interfaces of the load `token` while the files `failed` have failed. `image_protocols`
/// are the protocols that are loaded. `None` when the port knows no such load: it was started
/// again since, or the load has one file.
pub(crate) fn interfaces(
    token: &str,
    failed: BTreeSet<String>,
    image_protocols: &[ProtocolDefinition],
) -> Option<Arc<Interfaces>> {
    let mut current = CURRENT.lock().unwrap_or_else(PoisonError::into_inner);
    let batch = current.as_mut().filter(|batch| batch.token == token)?;
    if let Some((of, interfaces)) = &batch.interfaces
        && *of == failed
    {
        return Some(Arc::clone(interfaces));
    }
    let interfaces = Arc::new(batch.read_interfaces(&failed, image_protocols));
    batch.interfaces = Some((failed, Arc::clone(&interfaces)));
    Some(interfaces)
}

impl Batch {
    fn read_interfaces(
        &self,
        failed: &BTreeSet<String>,
        image_protocols: &[ProtocolDefinition],
    ) -> Interfaces {
        let mut trait_users = TraitUserCollector::default();
        let mut infos = Vec::new();
        let mut origins = Vec::new();
        let mut protocols = Vec::new();
        for file in &self.files {
            let ScannedSource {
                module,
                has_parse_errors,
                class_infos,
                ..
            } = &file.scanned;
            let failed = *has_parse_errors || failed.contains(&file.path);
            infos.extend(class_infos.iter().cloned());
            origins.extend(class_infos.iter().map(|_| (file, failed)));
            if failed && !module.protocols.is_empty() {
                continue;
            }
            trait_users.add_source_file(module, &file.path, &file.source, self.package.as_deref());
            protocols.extend(ProtocolRegistry::extract_protocol_infos(module));
        }
        trait_users.flatten(
            &mut infos,
            image_protocols.iter().cloned(),
            self.package.as_deref(),
        );
        let classes = infos
            .into_iter()
            .zip(origins)
            .map(|(info, (file, failed))| BatchClass {
                module_name: derive_class_module_name(
                    &info.name,
                    file.module_name.as_deref(),
                    false,
                ),
                info: Arc::new(info),
                other_module: file.other_module,
                path: file.path.as_str().into(),
                failed,
            })
            .collect();
        let places = (0..)
            .zip(&self.files)
            .map(|(place, file)| (file.path.as_str().into(), place))
            .collect();
        Interfaces {
            classes,
            protocols: protocols.into_iter().map(Arc::new).collect(),
            protocol_defs: trait_users.protocol_defs().to_vec(),
            protocol_sources: trait_users.protocol_sources().clone(),
            places,
        }
    }
}

impl Interfaces {
    /// What the image will be when the load gets to the file at `path`, as far as the files before
    /// it change that (BT-7297). A load compiles all files before it loads the first one, and the
    /// code should be what it would be with each file compiled at its turn: it relies on the
    /// classes that are loaded by then. The runtime compares that itself when it loads the module,
    /// so a file that fails to load after all makes calls slower, not wrong.
    ///
    /// Answers whether the file is one of the load. If not, the image is as it was.
    #[must_use]
    pub(crate) fn arrive_before(&self, path: &str, image: &mut Image<'_>) -> bool {
        let Some(place) = self.places.get(path) else {
            return false;
        };
        let arrived: HashMap<&str, &BatchClass> = self
            .classes
            .iter()
            .filter(|class| !class.failed && self.places[&class.path] < *place)
            .map(|class| (class.info.name.as_str(), class))
            .collect();
        // A module has the classes of its file, so one that it had before is gone.
        let modules: HashSet<&str> = arrived
            .values()
            .map(|class| class.module_name.as_str())
            .collect();
        let gone: HashSet<String> = image
            .class_modules
            .iter()
            .filter(|(name, module)| {
                modules.contains(module.as_str()) && !arrived.contains_key(name.as_str())
            })
            .map(|(name, _)| name.clone())
            .collect();
        image.class_modules.retain(|name, _| !gone.contains(name));
        image.superclasses.retain(|name, _| !gone.contains(name));
        image.classes.retain(|class| {
            !gone.contains(class.name.as_str()) && !arrived.contains_key(class.name.as_str())
        });
        for (name, class) in arrived {
            let name = name.to_string();
            match &class.info.superclass {
                Some(superclass) => image
                    .superclasses
                    .insert(name.clone(), superclass.to_string()),
                None => image.superclasses.remove(&name),
            };
            image.class_modules.insert(name, class.module_name.clone());
            image.classes.push(ClassInfo::clone(&class.info));
        }
        true
    }
}

/// What a request says of the classes that are loaded.
pub(crate) struct Image<'a> {
    pub classes: &'a mut Vec<ClassInfo>,
    pub class_modules: &'a mut HashMap<String, String>,
    pub superclasses: &'a mut HashMap<String, String>,
}

/// What a request of a load is compiled against: the image, with the new interfaces in it.
pub(crate) struct Overlaid {
    pub classes: Vec<Arc<ClassInfo>>,
    pub protocols: Vec<Arc<ProtocolInfo>>,
    pub protocol_defs: Vec<ProtocolDefinition>,
    pub protocol_sources: ProtocolSourceMap,
    /// The module of each class of the load that is not loaded yet, and that will get the module
    /// that its name gives. One that is loaded is called in the module where it is: the runtime
    /// notes it when a class moves (BT-7099).
    pub class_modules: HashMap<String, String>,
    /// The other ones that are not loaded yet: that module has another class, a renamed one
    /// (`CodegenOptions::with_unpinned_classes`, `beamtalk_repl_module_owner`).
    pub unpinned: HashSet<String>,
    /// The classes of which the image does not have the new version yet, so that the runtime
    /// would find a fact about them wrong
    /// (`CodegenOptions::with_unsettled_classes`).
    pub unsettled: HashSet<String>,
}

/// The classes and protocols of the image, with those of the load in place of the ones of the same
/// name, for the file that is parsed as `module`. `class_modules` are the modules of the classes
/// in the image.
pub(crate) fn overlay(
    interfaces: &Interfaces,
    module: &Module,
    image_classes: Vec<ClassInfo>,
    image_protocols: Vec<ProtocolInfo>,
    image_protocol_defs: Vec<ProtocolDefinition>,
    image_protocol_sources: ProtocolSourceMap,
    image_class_modules: &HashMap<String, String>,
) -> Overlaid {
    // The last declaration of a name decides, as in the build.
    let mut new: HashMap<&str, &BatchClass> = interfaces
        .classes
        .iter()
        .map(|class| (class.info.name.as_str(), class))
        .collect();
    let image: HashMap<&str, &ClassInfo> = image_classes
        .iter()
        .map(|class| (class.name.as_str(), class))
        .collect();
    keep_failed_superclasses(module, &mut new, &image);

    let unsettled = new
        .iter()
        .filter(|(name, class)| {
            image.get(*name).is_none_or(|old| {
                !same_facts(old, &class.info)
                    || Some(&class.module_name) != image_class_modules.get(**name)
            })
        })
        .map(|(name, _)| (*name).to_string())
        .collect();
    let taken: HashSet<&String> = image_class_modules.values().collect();
    let (unpinned, first_loads): (Vec<_>, Vec<_>) = new
        .iter()
        .filter(|(name, _)| !image_class_modules.contains_key(**name))
        .partition(|(_, class)| class.other_module || taken.contains(&class.module_name));
    let unpinned = unpinned
        .into_iter()
        .map(|(name, _)| (*name).to_string())
        .collect();
    let class_modules = first_loads
        .into_iter()
        .map(|(name, class)| ((*name).to_string(), class.module_name.clone()))
        .collect();

    let new_protocols: HashSet<&str> = interfaces
        .protocols
        .iter()
        .map(|protocol| protocol.name.as_str())
        .collect();
    let replaced = |name: &str| new.contains_key(name) || new_protocols.contains(name);
    let mut protocols = interfaces.protocols.clone();
    protocols.extend(
        image_protocols
            .into_iter()
            .filter(|protocol| !replaced(&protocol.name))
            .map(Arc::new),
    );
    // The first definition of a name wins, and the package's own come before a dependency's.
    let mut protocol_defs = interfaces.protocol_defs.clone();
    protocol_defs.extend(
        image_protocol_defs
            .into_iter()
            .filter(|protocol| protocol.package.is_some() || !replaced(&protocol.name.name)),
    );
    let mut protocol_sources = interfaces.protocol_sources.clone();
    beamtalk_core::semantic_analysis::protocol_source::merge_protocol_sources(
        &mut protocol_sources,
        image_protocol_sources,
    );
    let mut classes: Vec<Arc<ClassInfo>> =
        new.values().map(|class| Arc::clone(&class.info)).collect();
    classes.sort_by(|a, b| a.name.cmp(&b.name));
    let kept: Vec<bool> = image_classes
        .iter()
        .map(|class| !replaced(&class.name))
        .collect();
    classes.extend(
        image_classes
            .into_iter()
            .zip(kept)
            .filter_map(|(class, kept)| kept.then(|| Arc::new(class))),
    );
    Overlaid {
        classes,
        protocols,
        protocol_defs,
        protocol_sources,
        class_modules,
        unpinned,
        unsettled,
    }
}

/// Take the superclasses of `module`'s classes that did not load out of `new`, if the image has
/// them.
fn keep_failed_superclasses(
    module: &Module,
    new: &mut HashMap<&str, &BatchClass>,
    image: &HashMap<&str, &ClassInfo>,
) {
    let mut seen = HashSet::new();
    for class in &module.classes {
        let mut next = class.superclass.as_ref().map(|name| name.name.clone());
        while let Some(name) = next {
            if !seen.insert(name.clone()) {
                break;
            }
            let old = image.get(name.as_str());
            next = match (new.get(name.as_str()), old) {
                (Some(class), Some(old)) if class.failed => {
                    new.remove(name.as_str());
                    old.superclass.clone()
                }
                (Some(class), _) => class.info.superclass.clone(),
                (None, old) => old.and_then(|old| old.superclass.clone()),
            };
        }
    }
}

/// Whether what compiled code relies on about a class (`ClassAssumption`) is so in both versions.
fn same_facts(old: &ClassInfo, new: &ClassInfo) -> bool {
    fn class_side(class: &ClassInfo) -> BTreeSet<&str> {
        class
            .class_methods
            .iter()
            .map(|method| method.selector.as_str())
            .collect()
    }
    let getters = |class: &ClassInfo| -> BTreeSet<String> {
        class.slot_getters.iter().map(ToString::to_string).collect()
    };
    old.superclass == new.superclass
        && class_side(old) == class_side(new)
        && getters(old) == getters(new)
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::source_analysis::{lex_with_eof, parse};

    /// The files of a load, each `(name, source)`, in the modules `bt@pkg@name`.
    fn batch(files: &[(&str, &str)]) -> Batch {
        Batch {
            token: "token".to_string(),
            package: Some("pkg".to_string()),
            files: files
                .iter()
                .map(|(name, source)| BatchFile {
                    path: (*name).to_string(),
                    source: (*source).to_string(),
                    module_name: Some(format!("bt@pkg@{name}")),
                    other_module: name.contains("__"),
                    scanned: scan_source(source, Some("pkg")),
                })
                .collect(),
            interfaces: None,
        }
    }

    /// What `file` is compiled against in the load of `new`, of which `failed` failed, while the
    /// image has `old`.
    fn overlaid(
        file: &str,
        old: &[(&str, &str)],
        new: &[(&str, &str)],
        failed: &[&str],
    ) -> Overlaid {
        let failed = failed.iter().map(ToString::to_string).collect();
        let interfaces = batch(new).read_interfaces(&failed, &[]);
        let image = batch(old).read_interfaces(&BTreeSet::new(), &[]);
        let modules = image
            .classes
            .iter()
            .map(|class| (class.info.name.to_string(), class.module_name.clone()))
            .collect();
        overlay(
            &interfaces,
            &parse(lex_with_eof(file)).0,
            image
                .classes
                .iter()
                .map(|class| ClassInfo::clone(&class.info))
                .collect(),
            image
                .protocols
                .iter()
                .map(|protocol| ProtocolInfo::clone(protocol))
                .collect(),
            image.protocol_defs,
            image.protocol_sources,
            &modules,
        )
    }

    /// The selectors of a class, its instance side and then its class side.
    fn selectors(overlaid: &Overlaid, class: &str) -> Vec<String> {
        let found: Vec<_> = overlaid
            .classes
            .iter()
            .filter(|info| info.name == class)
            .collect();
        assert_eq!(found.len(), 1, "`{class}` must be there once");
        let mut selectors: Vec<String> = found[0]
            .methods
            .iter()
            .chain(&found[0].class_methods)
            .map(|method| method.selector.to_string())
            .collect();
        selectors.sort();
        selectors
    }

    fn unsettled(overlaid: &Overlaid) -> Vec<&str> {
        let mut names: Vec<&str> = overlaid.unsettled.iter().map(String::as_str).collect();
        names.sort_unstable();
        names
    }

    const CALLER: &str = "Object subclass: Caller\n  go => 1\n";

    #[test]
    fn the_new_version_of_a_class_takes_the_place_of_the_loaded_one() {
        let overlaid = overlaid(
            CALLER,
            &[
                ("a", "Object subclass: Aaa\n  old => 1\n"),
                ("k", "Object subclass: Kept\n  kept => 1\n"),
            ],
            &[
                ("a", "Value subclass: Aaa\n  new1 => 1\n"),
                ("b", "Object subclass: Bbb\n  b => 1\n"),
            ],
            &[],
        );
        assert_eq!(selectors(&overlaid, "Aaa"), ["new1"]);
        assert_eq!(selectors(&overlaid, "Bbb"), ["b"]);
        assert_eq!(selectors(&overlaid, "Kept"), ["kept"]);
        assert_eq!(unsettled(&overlaid), ["Aaa", "Bbb"]);
        // A class that is loaded is called where it is.
        let modules = HashMap::from([("Bbb".to_string(), "bt@pkg@b".to_string())]);
        assert_eq!(overlaid.class_modules, modules);
        assert!(overlaid.unpinned.is_empty());
    }

    /// `Old renameTo: #Renamed` leaves `Renamed` in the module of `Old`, so a new `Old` gets
    /// another one.
    #[test]
    fn a_class_whose_module_has_another_class_is_unpinned() {
        let overlaid = overlaid(
            CALLER,
            &[("old", "Object subclass: Renamed\n")],
            &[("old", "Object subclass: Old\n")],
            &[],
        );
        assert!(overlaid.class_modules.is_empty());
        assert_eq!(overlaid.unpinned, HashSet::from(["Old".to_string()]));
    }

    /// The new name of a class in its file: the old class stays in the module of the file. An
    /// earlier load can still change which module the new one gets, until it is loaded.
    #[test]
    fn a_class_with_a_new_name_in_its_file_is_unpinned_until_it_is_loaded() {
        let old = ("old", "Object subclass: Old\n");
        let new = ("old__2", "Object subclass: New\n");
        let first = overlaid(CALLER, &[old], &[new], &[]);
        assert!(first.class_modules.is_empty());
        assert_eq!(first.unpinned, HashSet::from(["New".to_string()]));
        assert_eq!(unsettled(&first), ["New"]);
        let loaded = overlaid(CALLER, &[old, new], &[new], &[]);
        assert!(loaded.class_modules.is_empty() && loaded.unpinned.is_empty());
        assert!(unsettled(&loaded).is_empty());
    }

    /// A file outside the workspace's project has the module that its class names, which is not the
    /// one of its package.
    #[test]
    fn a_class_without_a_module_name_has_the_one_that_it_is_compiled_to() {
        let mut batch = batch(&[("a", "Object subclass: AbC\n")]);
        batch.files[0].module_name = None;
        let interfaces = batch.read_interfaces(&BTreeSet::new(), &[]);
        assert_eq!(interfaces.classes[0].module_name, "bt@ab_c");
    }

    /// Once it is loaded, a class of the load is as settled as any other, and so is one of which
    /// only method bodies or instance methods changed.
    #[test]
    fn a_class_is_unsettled_only_while_a_fact_of_it_differs() {
        let old = "Object subclass: Aaa\n  a => 1\n  class c => 1\n";
        for (new, expected) in [
            (old, &[][..]),
            ("Object subclass: Aaa\n  b => 2\n  class c => 2\n", &[]),
            ("Object subclass: Aaa\n  a => 1\n  class d => 1\n", &["Aaa"]),
            ("Value subclass: Aaa\n  a => 1\n  class c => 1\n", &["Aaa"]),
        ] {
            let overlaid = overlaid(CALLER, &[("a", old)], &[("a", new)], &[]);
            assert_eq!(unsettled(&overlaid), expected, "{new}");
        }
        let moved = overlaid(CALLER, &[("a", old)], &[("sub@a", old)], &[]);
        assert_eq!(unsettled(&moved), ["Aaa"]);
    }

    /// The code of a subclass fits the superclass that is loaded; other code is checked against
    /// the file that failed.
    #[test]
    fn a_subclass_sees_the_loaded_version_of_a_superclass_that_failed() {
        let old = [("a", "Value subclass: Aaa\n  old => 1\n")];
        let new = [
            ("a", "Value subclass: Aaa\n  new1 => 1\n"),
            ("m", "Aaa subclass: Mid\n  mid => 1\n"),
        ];
        let below = "Mid subclass: Low\n  low => 1\n";
        for (file, failed, expected) in [
            (below, &["a"][..], "old"),
            (below, &[], "new1"),
            (CALLER, &["a"], "new1"),
        ] {
            let overlaid = overlaid(file, &old, &new, failed);
            assert_eq!(selectors(&overlaid, "Aaa"), [expected], "{file} {failed:?}");
        }
        // One that is loaded for the first time has no other version.
        let first = overlaid(below, &[], &new, &["a"]);
        assert_eq!(selectors(&first, "Aaa"), ["new1"]);
    }

    /// A class gets the methods of the protocol that is loaded.
    #[test]
    fn a_protocol_that_failed_stays_the_loaded_one() {
        let protocol = |method: &str| {
            format!("Protocol define: Prot\n  one -> Integer\n\n  {method} -> Integer => 3\n")
        };
        let (old, new) = (protocol("odd"), protocol("even"));
        let user = "Value subclass: User\n  uses: Prot\n\n  one -> Integer => 1\n";
        let files = [("p", new.as_str()), ("u", user)];
        let image = [("p", old.as_str()), ("u", user)];
        let defs = |overlaid: &Overlaid| -> Vec<String> {
            overlaid
                .protocol_defs
                .iter()
                .flat_map(|protocol| &protocol.provided_methods)
                .map(|method| method.selector.name().to_string())
                .collect()
        };
        let loaded = overlaid(CALLER, &image, &files, &[]);
        assert_eq!(selectors(&loaded, "User"), ["even", "one"]);
        assert_eq!(defs(&loaded), ["even"]);
        let failed = overlaid(CALLER, &image, &files, &["p"]);
        assert_eq!(defs(&failed), ["odd"]);
        assert_eq!(failed.protocols.len(), 1);
    }

    /// The image, as the file at `path` finds it when the files of `new` before it are loaded.
    /// Each class with its module and its superclass.
    fn image_at(
        path: &str,
        old: &[(&str, &str)],
        new: &[(&str, &str)],
        failed: &[&str],
    ) -> Vec<(String, String, String)> {
        let failed = failed.iter().map(ToString::to_string).collect();
        let image = batch(old).read_interfaces(&BTreeSet::new(), &[]);
        let mut classes: Vec<_> = image
            .classes
            .iter()
            .map(|class| ClassInfo::clone(&class.info))
            .collect();
        let mut class_modules: HashMap<_, _> = image
            .classes
            .iter()
            .map(|class| (class.info.name.to_string(), class.module_name.clone()))
            .collect();
        let mut superclasses: HashMap<_, _> = classes
            .iter()
            .filter_map(|class| {
                Some((
                    class.name.to_string(),
                    class.superclass.as_ref()?.to_string(),
                ))
            })
            .collect();
        let known = batch(new).read_interfaces(&failed, &[]).arrive_before(
            path,
            &mut Image {
                classes: &mut classes,
                class_modules: &mut class_modules,
                superclasses: &mut superclasses,
            },
        );
        assert_eq!(known, new.iter().any(|(file, _)| *file == path));
        let mut names: Vec<_> = classes
            .iter()
            .map(|class| {
                let name = class.name.to_string();
                assert_eq!(
                    superclasses.get(&name).map(String::as_str),
                    class.superclass.as_deref()
                );
                (
                    name.clone(),
                    class_modules.remove(&name).expect("a module"),
                    superclasses.remove(&name).unwrap_or_default(),
                )
            })
            .collect();
        assert!(class_modules.is_empty() && superclasses.is_empty());
        names.sort();
        names
    }

    fn row(name: &str, file: &str, superclass: &str) -> (String, String, String) {
        (name.into(), format!("bt@pkg@{file}"), superclass.into())
    }

    #[test]
    fn a_file_finds_the_files_before_it() {
        let old = [
            ("a", "Object subclass: A\n"),
            ("b", "Object subclass: B\n"),
            ("other", "Object subclass: Other\n"),
        ];
        let new = [
            ("n", "Value subclass: N\n"),
            ("a", "Value subclass: A\n"),
            ("b", "Value subclass: B\n"),
        ];
        let other = row("Other", "other", "Object");
        assert_eq!(
            image_at("b", &old, &new, &[]),
            [
                row("A", "a", "Value"),
                row("B", "b", "Object"),
                row("N", "n", "Value"),
                other.clone()
            ]
        );
        // What failed is as it was.
        assert_eq!(
            image_at("b", &old, &new, &["a", "n"]),
            [row("A", "a", "Object"), row("B", "b", "Object"), other]
        );
        // The first file finds the image, and so does one that is not in the load.
        let before = image_at("n", &old, &new, &[]);
        assert_eq!(before, image_at("elsewhere", &old, &new, &[]));
        assert_eq!(before.len(), 3);
    }

    #[test]
    fn a_renamed_class_takes_the_module() {
        assert_eq!(
            image_at(
                "b",
                &[("a", "Object subclass: A\n")],
                &[
                    ("a", "Object subclass: Renamed\n"),
                    ("b", "A subclass: B\n")
                ],
                &[],
            ),
            [row("Renamed", "a", "Object")]
        );
    }

    #[test]
    fn a_class_before_the_file_is_settled() {
        let old = [("a", "Object subclass: A\n  class one => 1\n")];
        let new = [
            ("a", "Object subclass: A\n  class two => 2\n"),
            ("b", "Object subclass: B\n  go => A two\n"),
        ];
        let interfaces = batch(&new).read_interfaces(&BTreeSet::new(), &[]);
        let unsettled = |path: &str| {
            let image = batch(&old).read_interfaces(&BTreeSet::new(), &[]);
            let mut classes = vec![ClassInfo::clone(&image.classes[0].info)];
            let mut class_modules = HashMap::from([("A".to_string(), "bt@pkg@a".to_string())]);
            let mut superclasses = HashMap::new();
            assert!(interfaces.arrive_before(
                path,
                &mut Image {
                    classes: &mut classes,
                    class_modules: &mut class_modules,
                    superclasses: &mut superclasses,
                },
            ));
            overlay(
                &interfaces,
                &parse(lex_with_eof("")).0,
                classes,
                vec![],
                vec![],
                ProtocolSourceMap::default(),
                &class_modules,
            )
            .unsettled
        };
        assert_eq!(unsettled("a").len(), 2);
        assert_eq!(unsettled("b"), HashSet::from(["B".to_string()]));
    }
}
