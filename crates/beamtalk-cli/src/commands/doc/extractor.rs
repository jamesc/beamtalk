// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Source file discovery and class/method info extraction.
//!
//! **DDD Context:** CLI / Documentation

use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::collections::{HashMap, HashSet};
use std::fs;
use tracing::{debug, warn};

/// Information about a documented class.
pub struct ClassInfo {
    /// The class name (e.g., `Counter`).
    pub name: String,
    /// The superclass name, if any (e.g., `Actor`).
    pub superclass: Option<String>,
    /// Whether this is a sealed class (cannot be subclassed).
    pub is_sealed: bool,
    /// Whether this is an abstract class (cannot be instantiated).
    pub is_abstract: bool,
    /// Whether only the class's own package may name it (ADR 0071).
    pub is_internal: bool,
    /// The class-level doc comment extracted from source.
    pub doc_comment: Option<String>,
    /// Instance methods defined on the class.
    pub methods: Vec<MethodInfo>,
    /// Class-side methods defined on the class.
    pub class_methods: Vec<MethodInfo>,
    pub source_file: Option<String>,
    pub source_root: Option<String>,
}

/// Information about a documented method.
pub struct MethodInfo {
    /// The selector (e.g., `at:put:`).
    pub selector: String,
    /// The formatted method signature (e.g., `at: index put: value`).
    pub signature: String,
    /// The method-level doc comment extracted from source.
    pub doc_comment: Option<String>,
    pub line_number: Option<usize>,
    /// Whether this method is sealed (cannot be overridden).
    pub is_sealed: bool,
    /// Whether only the method's own package may send it (ADR 0071).
    pub is_internal: bool,
}

/// Find all `.bt` source files in a path, recursing into subdirectories.
///
/// Matches `build::find_source_files`, so `beamtalk doc` documents every class
/// that `beamtalk build` compiles — including classes in `src/` subdirectories
/// (user packages) or `stdlib/src/` subdirectories.
///
/// Build/VCS directories are excluded (`FileWalker::source_files()`)
/// — `build::find_source_files` avoids them by preferring the package's
/// `src/` subdirectory, but `doc` walks whatever path it is handed, so
/// pointing it at a package root would otherwise pull in every dependency's
/// classes from `_build/deps/`.
///
/// A folder below `path` that holds another project (its own
/// `beamtalk.toml`) is skipped when `path` lies in a project (BT-7268,
/// `FileWalker::skip_nested_packages`): `doc .` documents the project, not one
/// kept inside it.
pub(super) fn find_source_files(path: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    beamtalk_core::file_walker::FileWalker::source_files()
        .skip_nested_packages(true)
        .walk(path)
}

/// Parse a `.bt` source file and extract class documentation info.
///
/// Reads through [`beamtalk_core::doc_extract::extract_doc_class`], the same
/// extraction the MCP class corpus uses (BT-6177).
pub(super) fn parse_class_info(root: &Utf8Path, path: &Utf8Path) -> Result<Option<ClassInfo>> {
    use beamtalk_core::doc_extract::{DocExtractError, DocMethod, extract_doc_class};

    let source = fs::read_to_string(path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{path}'"))?;

    let class = match extract_doc_class(&source) {
        Ok(class) => class,
        Err(DocExtractError::ParseErrors) => {
            warn!("Skipping '{}': parse errors detected", path);
            return Ok(None);
        }
        Err(DocExtractError::NoClass) => {
            debug!("No class definition in '{}'", path);
            return Ok(None);
        }
    };

    let source_file = path
        .strip_prefix(root)
        .ok()
        .map(|p| p.as_str().to_string())
        .or_else(|| path.file_name().map(String::from));

    let to_info = |m: DocMethod| MethodInfo {
        selector: m.selector,
        signature: m.signature,
        doc_comment: m.doc_comment,
        line_number: m.line_number,
        is_sealed: m.is_sealed,
        is_internal: m.is_internal,
    };

    Ok(Some(ClassInfo {
        name: class.name,
        superclass: class.superclass,
        is_sealed: class.is_sealed,
        is_abstract: class.is_abstract,
        is_internal: class.is_internal,
        doc_comment: class.doc_comment,
        methods: class.methods.into_iter().map(to_info).collect(),
        class_methods: class.class_methods.into_iter().map(to_info).collect(),
        source_file,
        source_root: Some(root.as_str().to_string()),
    }))
}

/// Collect inherited methods by walking the class hierarchy.
///
/// Includes cycle detection to prevent infinite loops from malformed hierarchies.
pub(super) fn collect_inherited_methods<'a>(
    class: &ClassInfo,
    hierarchy: &'a HashMap<String, String>,
    methods_by_class: &'a HashMap<String, &'a ClassInfo>,
) -> Vec<(&'a str, &'a [MethodInfo])> {
    let mut inherited = Vec::new();
    let mut visited = HashSet::new();

    let Some(ref superclass_name) = class.superclass else {
        return inherited;
    };

    // Walk from superclass upward
    let mut current: Option<&'a String> = hierarchy
        .keys()
        .find(|k| k.as_str() == superclass_name.as_str());

    // If superclass not in hierarchy keys, try looking it up in methods_by_class directly
    if current.is_none() {
        if let Some((key, parent)) = methods_by_class.get_key_value(superclass_name.as_str())
            && !parent.methods.is_empty()
        {
            inherited.push((key.as_str(), parent.methods.as_slice()));
        }
        return inherited;
    }

    while let Some(parent_name) = current {
        if !visited.insert(parent_name.as_str()) {
            break; // cycle detected
        }
        if let Some(parent) = methods_by_class.get(parent_name.as_str())
            && !parent.methods.is_empty()
        {
            inherited.push((parent_name.as_str(), parent.methods.as_slice()));
        }
        current = hierarchy.get(parent_name.as_str());
    }

    inherited
}
