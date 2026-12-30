// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The package-level knowledge is built once per build and shared by every
//! file (BT-6044): no file deep-copies the package's classes.

use super::*;
use crate::beam_compiler::{AnalysedSource, analyse_source};
use std::sync::Arc;

/// Analyses every file of a three-file package the way Pass 2 does and checks,
/// for each, that its class hierarchy holds the *same* `ClassInfo` allocations
/// the package context holds — a deep clone would hand it a different one.
#[test]
fn every_file_of_a_build_analyses_against_the_one_shared_package_context() {
    let temp = TempDir::new().unwrap();
    let project_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
    let src_path = project_path.join("src");
    fs::create_dir_all(&src_path).unwrap();
    let files = [
        (
            "helper.bt",
            "Value subclass: Helper\n  greet -> Integer => 1\n",
        ),
        (
            "main.bt",
            "Object subclass: Main\n  run -> Integer => Helper new greet\n",
        ),
        (
            "lone.bt",
            "Object subclass: Lone\n  value -> Integer => 1\n",
        ),
    ];
    let mut source_files = Vec::new();
    for (name, source) in &files {
        write_test_file(&src_path.join(name), source);
        source_files.push(src_path.join(name));
    }
    let (class_module_index, class_superclass_index, all_class_infos, _cached_asts) =
        build_class_module_index(&source_files, Some(&src_path), "app").unwrap();
    let ctx = CompileContext {
        hierarchy: ClassHierarchyContext {
            class_module_index,
            class_superclass_index,
            package: beamtalk_core::semantic_analysis::PackageContext::new()
                .with_classes(all_class_infos)
                .into_shared(),
        },
        ..CompileContext::default()
    };

    let package = Arc::clone(&ctx.hierarchy.package);
    assert_eq!(package.classes().len(), 3);
    for (name, _) in &files {
        let AnalysedSource {
            diagnostics,
            analysed,
            ..
        } = analyse_source(&src_path.join(name), &default_options(), &ctx, None).unwrap();
        assert!(diagnostics.is_empty(), "{name}: {diagnostics:?}");

        // One context for the whole build, however many files ran.
        assert!(
            Arc::ptr_eq(&package, &ctx.hierarchy.package),
            "{name}: the package context was rebuilt"
        );
        // The classes the file did not declare itself are the package's own
        // allocations, not copies of them.
        let own: Vec<&str> = analysed
            .module
            .classes
            .iter()
            .map(|c| c.name.name.as_str())
            .collect();
        let mut shared = 0;
        for class in package.classes() {
            if own.contains(&class.name.as_str()) {
                continue;
            }
            assert!(
                analysed
                    .result
                    .class_hierarchy
                    .shares_class_with(&class.name, class),
                "{name}: `{}` was copied into the file's hierarchy",
                class.name
            );
            shared += 1;
        }
        assert_eq!(shared, 2, "{name}: expected the two other files' classes");
    }
}
