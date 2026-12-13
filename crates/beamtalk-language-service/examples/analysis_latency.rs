// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Latency of hover, completion, signature help and go-to-definition on a
//! large file inside a multi-file project (BT-6041).
//!
//! Run with `cargo run --release -p beamtalk-language-service --example
//! analysis_latency`. Uses only the public `LanguageService` API, so the same
//! file measures a tree before and after a change.
//!
//! Two figures per request kind, both the median over every sampled position:
//!
//! * **warm**: the file text is unchanged since the previous request, which is
//!   what hovering or moving the cursor does.
//! * **first after edit**: `update_file` with a one-character change, then one
//!   request, which is what a keystroke followed by a completion does.

use beamtalk_language_service::{LanguageService, Position, SimpleLanguageService};
use camino::Utf8PathBuf;
use std::time::{Duration, Instant};

const SAMPLES: usize = 24;
const WARM_ROUNDS: usize = 3;

fn stdlib_dir() -> Utf8PathBuf {
    Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../stdlib/src")
}

fn load_project(names: Option<&[&str]>) -> Vec<(Utf8PathBuf, String)> {
    let mut files: Vec<_> = std::fs::read_dir(stdlib_dir())
        .expect("stdlib/src")
        .filter_map(Result::ok)
        .map(|e| e.path())
        .filter(|p| p.extension().is_some_and(|e| e == "bt"))
        .filter(|p| {
            names.is_none_or(|n| {
                n.iter()
                    .any(|n| p.file_name().is_some_and(|f| f.to_string_lossy() == *n))
            })
        })
        .map(|p| {
            let text = std::fs::read_to_string(&p).expect("read");
            (Utf8PathBuf::from_path_buf(p).expect("utf8"), text)
        })
        .collect();
    files.sort();
    files
}

/// Positions at the start of an identifier on evenly spread code lines.
fn sample_positions(text: &str) -> Vec<Position> {
    let lines: Vec<(usize, &str)> = text
        .lines()
        .enumerate()
        .filter(|(_, l)| {
            let t = l.trim_start();
            !t.is_empty() && !t.starts_with("//") && !t.starts_with("///") && l.len() > 12
        })
        .collect();
    let step = (lines.len() / SAMPLES).max(1);
    lines
        .iter()
        .step_by(step)
        .take(SAMPLES)
        .map(|(n, l)| {
            let col = l.len() - l.trim_start().len() + 2;
            Position::new(
                u32::try_from(*n).expect("line"),
                u32::try_from(col).expect("col"),
            )
        })
        .collect()
}

fn median(mut v: Vec<Duration>) -> Duration {
    v.sort();
    v[v.len() / 2]
}

type Request = fn(&SimpleLanguageService, &Utf8PathBuf, Position);

fn requests() -> Vec<(&'static str, Request)> {
    vec![
        ("hover", |s, f, p| {
            let _ = s.hover(f, p);
        }),
        ("completion", |s, f, p| {
            let _ = s.completions(f, p);
        }),
        ("signature help", |s, f, p| {
            let _ = s.signature_help(f, p);
        }),
        ("definition", |s, f, p| {
            let _ = s.goto_definition(f, p);
        }),
    ]
}

fn measure(project: &[(Utf8PathBuf, String)], target: &str) {
    let mut service = SimpleLanguageService::new();
    service.update_files(project.iter().cloned());
    let (file, text) = project
        .iter()
        .find(|(p, _)| p.file_name() == Some(target))
        .expect("target in project")
        .clone();
    let positions = sample_positions(&text);
    println!(
        "\n{target} ({} lines) in a project of {} files ({} lines)",
        text.lines().count(),
        project.len(),
        project
            .iter()
            .map(|(_, t)| t.lines().count())
            .sum::<usize>()
    );
    println!(
        "{:<16} {:>12} {:>20}",
        "request", "warm", "first after edit"
    );
    for (name, request) in requests() {
        // Warm: text unchanged between requests.
        let mut warm = Vec::new();
        for _ in 0..WARM_ROUNDS {
            for &pos in &positions {
                let t = Instant::now();
                request(&service, &file, pos);
                warm.push(t.elapsed());
            }
        }
        // First request after an edit: append a trailing comment line so the
        // text version changes without moving any sampled position.
        let mut cold = Vec::new();
        for (i, &pos) in positions.iter().enumerate() {
            service.update_file(file.clone(), format!("{text}\n// edit {i}\n"));
            let t = Instant::now();
            request(&service, &file, pos);
            cold.push(t.elapsed());
        }
        service.update_file(file.clone(), text.clone());
        println!(
            "{name:<16} {:>9.3} ms {:>17.3} ms",
            median(warm).as_secs_f64() * 1e3,
            median(cold).as_secs_f64() * 1e3
        );
    }
}

fn main() {
    let all = load_project(None);
    measure(&all, "list.bt");
    measure(&all, "system_navigation.bt");
    let small = load_project(Some(&[
        "list.bt",
        "object.bt",
        "collection.bt",
        "integer.bt",
    ]));
    measure(&small, "list.bt");
}
