// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The "Available actors" listing as a short supervision tree.
//!
//! **DDD Context:** REPL — Result Rendering
//!
//! Pure functions over two replies: the `actors` list, which names every actor,
//! and the rows of `process-tree` (or `children`), which say which supervisor
//! holds what. The list decides *what* is shown: each of its actors appears
//! exactly once, on its own line or in a `×N` count. The rows only decide
//! *where*. Siblings whose whole subtrees hold the same classes are printed
//! once: the lines below a `×N` supervisor say what each of the N holds.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use serde::Deserialize;
use serde_json::Value;

use beamtalk_process::styled::Styled;

use crate::format::{OutputMode, format_actor_summary, paint_class};
use crate::response::ActorInfo;

/// One process of a supervision snapshot: a `process-tree` node, or a
/// `children` row with its parent filled in.
#[derive(Debug, Clone, Default, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TreeRow {
    /// Node-local pid text (`<0.123.0>`); `None` for a child mid-restart.
    pub pid: Option<String>,
    /// Beamtalk class name, `None` for a foreign process. A `children` row
    /// calls it `className`.
    #[serde(alias = "className")]
    pub class: Option<String>,
    /// Name the process is registered under.
    pub registered_name: Option<String>,
    /// `beamtalkSupervisor`, `beamtalkActor`, `otpSupervisor`, …
    pub kind: String,
    /// Live children of a supervisor.
    #[serde(default)]
    pub child_count: usize,
    /// Whether the process is a supervisor.
    #[serde(default)]
    pub is_supervisor: bool,
    /// The holding supervisor, `None` for a root.
    #[serde(default)]
    pub parent_pid: Option<String>,
}

/// An older workspace writes a tree pid as `#Pid<0.123.0>`.
fn local_pid(pid: String) -> String {
    match pid.strip_prefix("#Pid") {
        Some(rest) => rest.to_string(),
        None => pid,
    }
}

fn parse_rows(rows: &Value) -> Option<Vec<TreeRow>> {
    let mut rows = Vec::<TreeRow>::deserialize(rows).ok()?;
    for row in &mut rows {
        row.pid = row.pid.take().map(local_pid);
        row.parent_pid = row.parent_pid.take().map(local_pid);
    }
    Some(rows)
}

/// The rows of a `process-tree` reply's `value`, and whether it was cut.
/// `None` when the value is not that reply.
#[must_use]
pub fn parse_process_tree(value: &Value) -> Option<(Vec<TreeRow>, bool)> {
    let rows = parse_rows(value.get("nodes")?)?;
    Some((rows, value.get("truncated") == Some(&Value::Bool(true))))
}

/// The rows of a `children` reply's `value`, as children of `parent`.
#[must_use]
pub fn parse_children(value: &Value, parent: &str) -> Option<Vec<TreeRow>> {
    let mut rows = parse_rows(value.get("children")?)?;
    for row in &mut rows {
        row.parent_pid = Some(parent.to_string());
    }
    Some(rows)
}

/// Add the rows whose pid `rows` does not have yet. A row `rows` holds as a
/// root takes the parent `extra` gives it: the snapshot can reach a nested
/// registered supervisor as a root before it reaches its parent.
pub fn merge_rows(rows: &mut Vec<TreeRow>, extra: Vec<TreeRow>) {
    let mut known: HashMap<String, usize> = rows
        .iter()
        .enumerate()
        .filter_map(|(i, r)| Some((r.pid.clone()?, i)))
        .collect();
    for row in extra {
        if let Some(&i) = row.pid.as_ref().and_then(|p| known.get(p)) {
            if rows[i].parent_pid.is_none() {
                rows[i].parent_pid = row.parent_pid;
            }
            continue;
        }
        if let Some(pid) = &row.pid {
            known.insert(pid.clone(), rows.len());
        }
        rows.push(row);
    }
}

fn rows_by_parent(rows: &[TreeRow]) -> HashMap<&str, Vec<&TreeRow>> {
    let mut children: HashMap<&str, Vec<&TreeRow>> = HashMap::new();
    for row in rows {
        if let Some(parent) = row.parent_pid.as_deref() {
            children.entry(parent).or_default().push(row);
        }
    }
    children
}

/// Supervisors that report more live children than `rows` holds: the snapshot
/// does not list a large supervisor's children, and stops at its row limit.
/// The `children` op lists them.
#[must_use]
pub fn unlisted_supervisors(rows: &[TreeRow]) -> Vec<String> {
    let children = rows_by_parent(rows);
    rows.iter()
        .filter(|r| r.is_supervisor)
        .filter_map(|r| {
            let pid = r.pid.as_deref()?;
            let listed = children.get(pid).map_or(0, Vec::len);
            (r.child_count > listed).then(|| pid.to_string())
        })
        .collect()
}

/// Start order within one node: `<node.number.serial>` by serial, then number.
fn pid_order(pid: &str) -> (u64, u64, u64) {
    let mut parts = pid
        .trim_matches(['<', '>'])
        .split('.')
        .map(|p| p.parse().unwrap_or(u64::MAX));
    let node = parts.next().unwrap_or(u64::MAX);
    let number = parts.next().unwrap_or(u64::MAX);
    let serial = parts.next().unwrap_or(u64::MAX);
    (node, serial, number)
}

/// A node of the tree to print.
enum Entry<'a> {
    Actor(&'a ActorInfo),
    Supervisor {
        pid: &'a str,
        name: &'a str,
        /// Live children the snapshot has no row for.
        unlisted: usize,
        children: Vec<Entry<'a>>,
    },
}

/// The classes of an entry's whole subtree. Siblings of the same shape are
/// printed once, with a count.
#[derive(PartialEq, Eq, PartialOrd, Ord)]
struct Shape<'a> {
    supervisor: bool,
    name: &'a str,
    system: bool,
    /// Some children are not listed, so what is below is not known.
    partial: bool,
    /// Which shapes the children have, not how many of each.
    children: BTreeSet<Shape<'a>>,
}

impl<'a> Entry<'a> {
    fn shape(&self) -> Shape<'a> {
        match self {
            Entry::Actor(actor) => Shape {
                supervisor: false,
                name: actor.class.as_str(),
                system: actor.system,
                partial: false,
                children: BTreeSet::new(),
            },
            Entry::Supervisor {
                name,
                unlisted,
                children,
                ..
            } => Shape {
                supervisor: true,
                name,
                system: false,
                partial: *unlisted > 0,
                children: children.iter().map(Entry::shape).collect(),
            },
        }
    }
}

/// One printed line and the number of actors it stands for.
struct Line {
    text: Styled,
    actors: usize,
}

struct Walk<'a> {
    actors: HashMap<&'a str, &'a ActorInfo>,
    children: HashMap<&'a str, Vec<&'a TreeRow>>,
    visited: HashSet<&'a str>,
}

impl<'a> Walk<'a> {
    /// In pid order, which is start order until something restarts.
    /// (`which_children` has its own order, the reverse for a static
    /// supervisor.)
    fn entries(&mut self, rows: &[&'a TreeRow]) -> Vec<Entry<'a>> {
        let mut rows = rows.to_vec();
        rows.sort_by_key(|r| r.pid.as_deref().map(pid_order));
        rows.into_iter().filter_map(|r| self.entry(r)).collect()
    }

    /// `None` for what the listing leaves out: a process that is not a listed
    /// actor, and a foreign supervisor that holds none.
    fn entry(&mut self, row: &'a TreeRow) -> Option<Entry<'a>> {
        let pid = row.pid.as_deref()?;
        if !self.visited.insert(pid) {
            return None;
        }
        if !row.is_supervisor {
            return self.actors.get(pid).copied().map(Entry::Actor);
        }
        let below = self.children.get(pid).cloned().unwrap_or_default();
        let unlisted = row.child_count.saturating_sub(below.len());
        let children = self.entries(&below);
        if children.is_empty() && row.kind != "beamtalkSupervisor" {
            return None;
        }
        let name = row
            .class
            .as_deref()
            .or(row.registered_name.as_deref())
            .unwrap_or("supervisor");
        Some(Entry::Supervisor {
            pid,
            name,
            unlisted,
            children,
        })
    }
}

/// Print the children of a group of folded parents (at the top level, one list:
/// the roots). `at_least` marks the counts as lower bounds.
fn render(
    parents: &[&[Entry<'_>]],
    depth: usize,
    at_least: bool,
    mode: OutputMode,
    lines: &mut Vec<Line>,
) {
    // Each shape in order of first appearance, with its members under each parent.
    let mut index: BTreeMap<Shape<'_>, usize> = BTreeMap::new();
    let mut groups: Vec<Vec<Vec<&Entry<'_>>>> = Vec::new();
    for (parent, entries) in parents.iter().enumerate() {
        for entry in *entries {
            let group = *index.entry(entry.shape()).or_insert_with(|| {
                groups.push(vec![Vec::new(); parents.len()]);
                groups.len() - 1
            });
            groups[group][parent].push(entry);
        }
    }

    let indent = "  ".repeat(depth);
    let plus = if at_least { "+" } else { "" };
    for group in &groups {
        let members: Vec<&Entry<'_>> = group.iter().flatten().copied().collect();
        let fewest = group.iter().map(Vec::len).min().unwrap_or(0);
        let most = group.iter().map(Vec::len).max().unwrap_or(0);
        // How many of these each parent holds.
        let count = if fewest != most {
            format!(" ×{fewest}–{most}{plus}")
        } else if most > 1 {
            format!(" ×{most}{plus}")
        } else {
            String::new()
        };
        match members.first() {
            Some(Entry::Actor(actor)) => {
                let text = if members.len() == 1 {
                    format_actor_summary(actor, mode)
                } else {
                    let marker = if actor.system { " [system]" } else { "" };
                    paint_class(&actor.class, mode).then(format!("{count}{marker}"))
                };
                lines.push(Line {
                    text: Styled::from(indent.as_str()).then(text),
                    actors: members.len(),
                });
            }
            Some(Entry::Supervisor {
                pid,
                name,
                unlisted,
                ..
            }) => {
                let mut text = Styled::from(indent.as_str())
                    .then(paint_class(name, mode))
                    .then(count);
                if members.len() == 1 {
                    text.push(format!(" ({pid})"));
                }
                if *unlisted > 0 {
                    let same = members.iter().all(
                        |m| matches!(m, Entry::Supervisor { unlisted: n, .. } if n == unlisted),
                    );
                    let what = match (same, *unlisted) {
                        (true, 1) => "1 child".to_string(),
                        (true, n) => format!("{n} children"),
                        (false, _) => "children".to_string(),
                    };
                    text.push(format!(" ({what} not listed)"));
                }
                lines.push(Line { text, actors: 0 });
                let below: Vec<&[Entry<'_>]> = members
                    .iter()
                    .filter_map(|m| match m {
                        Entry::Supervisor { children, .. } => Some(children.as_slice()),
                        Entry::Actor(_) => None,
                    })
                    .collect();
                render(&below, depth + 1, at_least, mode, lines);
            }
            None => {}
        }
    }
}

/// The listing's lines, without the heading: supervisors and what they hold,
/// then the actors no supervisor in `rows` holds, the runtime's own last.
///
/// `cut` says the rows are known to be incomplete. A count in the tree is then
/// a lower bound (`×N+`), and an actor without a place may well have a
/// supervisor, so such actors are listed under a line that says so. At most
/// `max_lines` lines are kept, followed by one that says how much is left out.
#[must_use]
pub fn actor_tree_lines(
    actors: &[ActorInfo],
    rows: &[TreeRow],
    cut: bool,
    max_lines: usize,
    mode: OutputMode,
) -> Vec<Styled> {
    let known: HashSet<&str> = rows.iter().filter_map(|r| r.pid.as_deref()).collect();
    // Walk down from the supervisors without a parent, or with one the snapshot
    // does not hold. Every actor the walk does not reach goes at the top level.
    let roots: Vec<&TreeRow> = rows
        .iter()
        .filter(|r| r.is_supervisor)
        .filter(|r| r.parent_pid.as_deref().is_none_or(|p| !known.contains(p)))
        .collect();
    let mut walk = Walk {
        actors: actors.iter().map(|a| (a.pid.as_str(), a)).collect(),
        children: rows_by_parent(rows),
        visited: HashSet::new(),
    };
    let supervised = walk.entries(&roots);
    let mut loose: Vec<&ActorInfo> = actors
        .iter()
        .filter(|a| !walk.visited.contains(a.pid.as_str()))
        .collect();
    loose.sort_by_key(|a| (a.system, pid_order(&a.pid)));
    let loose: Vec<Entry<'_>> = loose.into_iter().map(Entry::Actor).collect();

    let mut lines = Vec::new();
    render(&[&supervised], 1, cut, mode, &mut lines);
    if cut && !loose.is_empty() {
        lines.push(Line {
            text: "  Not placed (the supervision tree was cut short):".into(),
            actors: 0,
        });
        render(&[&loose], 2, false, mode, &mut lines);
    } else {
        render(&[&loose], 1, false, mode, &mut lines);
    }

    if lines.len() <= max_lines {
        return lines.into_iter().map(|l| l.text).collect();
    }
    let hidden = lines.split_off(max_lines);
    let hidden_actors: usize = hidden.iter().map(|l| l.actors).sum();
    let (count, noun) = match hidden_actors {
        0 => (hidden.len(), "line"),
        n => (n, "actor"),
    };
    let s = if count == 1 { "" } else { "s" };
    let left_out = format!("{count} more {noun}{s}");
    let mut shown: Vec<Styled> = lines.into_iter().map(|l| l.text).collect();
    shown.push(Styled::from(format!(
        "  … and {left_out} (`Node current actors` lists every actor)"
    )));
    shown
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn actor(class: &str, n: u32) -> ActorInfo {
        ActorInfo {
            pid: format!("<0.{n}.0>"),
            class: class.to_string(),
            module: "m".to_string(),
            spawned_at: None,
            system: false,
        }
    }

    fn row(n: u32, class: &str, parent: Option<u32>) -> TreeRow {
        TreeRow {
            pid: Some(format!("<0.{n}.0>")),
            class: Some(class.to_string()),
            kind: "beamtalkActor".to_string(),
            parent_pid: parent.map(|p| format!("<0.{p}.0>")),
            ..TreeRow::default()
        }
    }

    fn sup(n: u32, class: &str, parent: Option<u32>, children: usize) -> TreeRow {
        TreeRow {
            kind: "beamtalkSupervisor".to_string(),
            is_supervisor: true,
            child_count: children,
            ..row(n, class, parent)
        }
    }

    fn lines(actors: &[ActorInfo], rows: &[TreeRow], cut: bool) -> Vec<String> {
        actor_tree_lines(actors, rows, cut, 30, OutputMode::Plain)
            .into_iter()
            .map(String::from)
            .collect()
    }

    /// A factory: two supervisors, a pool of 100, one actor from the prompt
    /// and the runtime's own transcript.
    fn factory() -> (Vec<ActorInfo>, Vec<TreeRow>) {
        let mut transcript = actor("TranscriptStream", 5);
        transcript.system = true;
        let mut actors = vec![transcript, actor("Dispatcher", 11), actor("Listener", 13)];
        let mut rows = vec![
            sup(10, "FactorySupervisor", None, 2),
            sup(12, "DashboardSupervisor", Some(10), 2),
            sup(14, "AcceptorPool", Some(12), 100),
        ];
        for n in 100..200 {
            actors.push(actor("Acceptor", n));
            rows.push(row(n, "Acceptor", Some(14)));
        }
        rows.push(row(13, "Listener", Some(12)));
        rows.push(row(11, "Dispatcher", Some(10)));
        actors.push(actor("Counter", 900));
        (actors, rows)
    }

    #[test]
    fn tree_with_counts_prompt_actors_and_system_actors_last() {
        let (actors, rows) = factory();
        assert_eq!(
            lines(&actors, &rows, false),
            [
                "  FactorySupervisor (<0.10.0>)",
                "    Dispatcher (<0.11.0>)",
                "    DashboardSupervisor (<0.12.0>)",
                "      Listener (<0.13.0>)",
                "      AcceptorPool (<0.14.0>)",
                "        Acceptor ×100",
                "  Counter (<0.900.0>)",
                "  TranscriptStream (<0.5.0>) [system]",
            ]
        );
    }

    #[test]
    fn a_row_whose_parent_is_missing_is_a_root() {
        let actors = [actor("Worker", 2)];
        let rows = [sup(1, "Orphan", Some(99), 1), row(2, "Worker", Some(1))];
        assert_eq!(
            lines(&actors, &rows, false),
            ["  Orphan (<0.1.0>)", "    Worker (<0.2.0>)"]
        );
        // An orphaned actor row is listed once, at the top level.
        assert_eq!(
            lines(&actors, &[row(2, "Worker", Some(99))], false),
            ["  Worker (<0.2.0>)"]
        );
    }

    #[test]
    fn a_parent_cycle_loses_no_actor() {
        let actors = [actor("A", 1), actor("B", 2)];
        let rows = [row(1, "A", Some(2)), row(2, "B", Some(1))];
        assert_eq!(
            lines(&actors, &rows, false),
            ["  A (<0.1.0>)", "  B (<0.2.0>)"]
        );
    }

    #[test]
    fn an_empty_workspace_has_no_lines() {
        assert!(lines(&[], &[], false).is_empty());
    }

    #[test]
    fn foreign_processes_and_empty_foreign_supervisors_are_left_out() {
        let mut foreign_sup = sup(1, "x", None, 1);
        foreign_sup.class = None;
        foreign_sup.kind = "otpSupervisor".to_string();
        let mut worker = row(2, "x", Some(1));
        worker.class = None;
        worker.kind = "otpProcess".to_string();
        assert!(lines(&[], &[foreign_sup, worker], false).is_empty());
    }

    #[test]
    fn childless_sibling_supervisors_are_counted() {
        let rows = [
            sup(1, "Top", None, 2),
            sup(2, "Pool", Some(1), 0),
            sup(3, "Pool", Some(1), 0),
        ];
        assert_eq!(lines(&[], &rows, false), ["  Top (<0.1.0>)", "    Pool ×2"]);
    }

    /// A server with `n` acceptors, each a supervisor of its own with an
    /// `Acceptor` and an empty `ConnectionSupervisor`, plus two actors that no
    /// supervisor started. Rows come newest first, as `which_children` has them.
    fn server(n: u32) -> (Vec<ActorInfo>, Vec<TreeRow>) {
        let mut actors = vec![actor("HTTPServer", 3), actor("Listener", 11)];
        let mut rows = vec![
            sup(10, "ServerSupervisor", None, 3),
            row(11, "Listener", Some(10)),
            sup(12, "AcceptorPoolSupervisor", Some(10), n as usize),
        ];
        for i in 0..n {
            let base = 100 + i * 3;
            rows.push(sup(base, "AcceptorSupervisor", Some(12), 2));
            rows.push(sup(base + 2, "ConnectionSupervisor", Some(base), 0));
            rows.push(row(base + 1, "Acceptor", Some(base)));
            actors.push(actor("Acceptor", base + 1));
        }
        actors.push(actor("ShutdownListener", 900));
        rows.push(row(900, "ShutdownListener", Some(10)));
        actors.push(actor("ClockTable", 950));
        rows.reverse();
        (actors, rows)
    }

    #[test]
    fn siblings_with_equal_subtrees_are_shown_once() {
        let (actors, rows) = server(100);
        assert_eq!(
            lines(&actors, &rows, false),
            [
                "  ServerSupervisor (<0.10.0>)",
                "    Listener (<0.11.0>)",
                "    AcceptorPoolSupervisor (<0.12.0>)",
                "      AcceptorSupervisor ×100",
                "        Acceptor",
                "        ConnectionSupervisor",
                "    ShutdownListener (<0.900.0>)",
                "  HTTPServer (<0.3.0>)",
                "  ClockTable (<0.950.0>)",
            ]
        );
    }

    #[test]
    fn folded_children_of_differing_numbers_show_the_range() {
        let actors = [actor("C", 3), actor("C", 4), actor("C", 6)];
        let rows = [
            sup(1, "Conn", None, 2),
            row(3, "C", Some(1)),
            row(4, "C", Some(1)),
            sup(5, "Conn", None, 1),
            row(6, "C", Some(5)),
        ];
        assert_eq!(lines(&actors, &rows, false), ["  Conn ×2", "    C ×1–2"]);
    }

    #[test]
    fn subtrees_with_different_classes_are_not_folded() {
        let actors = [actor("A", 2), actor("B", 4)];
        let rows = [
            sup(1, "S", None, 1),
            row(2, "A", Some(1)),
            sup(3, "S", None, 1),
            row(4, "B", Some(3)),
        ];
        assert_eq!(
            lines(&actors, &rows, false),
            [
                "  S (<0.1.0>)",
                "    A (<0.2.0>)",
                "  S (<0.3.0>)",
                "    B (<0.4.0>)",
            ]
        );
    }

    #[test]
    fn counts_from_a_cut_tree_are_lower_bounds() {
        let (actors, mut rows) = server(5);
        // The last two acceptor supervisors lost their children to the cut.
        rows.retain(|r| !matches!(r.parent_pid.as_deref(), Some("<0.109.0>" | "<0.112.0>")));
        assert_eq!(
            lines(&actors, &rows, true),
            [
                "  ServerSupervisor (<0.10.0>)",
                "    Listener (<0.11.0>)",
                "    AcceptorPoolSupervisor (<0.12.0>)",
                "      AcceptorSupervisor ×3+",
                "        Acceptor",
                "        ConnectionSupervisor",
                "      AcceptorSupervisor ×2+ (2 children not listed)",
                "    ShutdownListener (<0.900.0>)",
                "  Not placed (the supervision tree was cut short):",
                "    HTTPServer (<0.3.0>)",
                "    Acceptor ×2",
                "    ClockTable (<0.950.0>)",
            ]
        );
    }

    #[test]
    fn a_long_listing_is_bounded_and_counts_the_hidden_actors() {
        let actors: Vec<ActorInfo> = (1..=50).map(|n| actor(&format!("C{n}"), n)).collect();
        let out = actor_tree_lines(&actors, &[], false, 30, OutputMode::Plain);
        assert_eq!(out.len(), 31);
        assert_eq!(
            out[30],
            "  … and 20 more actors (`Node current actors` lists every actor)"
        );
    }

    #[test]
    fn a_cut_tree_says_which_actors_it_could_not_place() {
        let actors = [actor("Worker", 2), actor("Worker", 3), actor("Worker", 4)];
        let rows = [sup(1, "Pool", None, 3), row(2, "Worker", Some(1))];
        assert_eq!(
            lines(&actors, &rows, true),
            [
                "  Pool (<0.1.0>) (2 children not listed)",
                "    Worker (<0.2.0>)",
                "  Not placed (the supervision tree was cut short):",
                "    Worker ×2",
            ]
        );
    }

    #[test]
    fn unlisted_supervisors_are_those_short_of_rows() {
        let rows = [
            sup(1, "Top", None, 1),
            sup(2, "Pool", Some(1), 300),
            sup(3, "Idle", None, 0),
        ];
        assert_eq!(unlisted_supervisors(&rows), ["<0.2.0>"]);
    }

    #[test]
    fn parses_both_replies_and_merges_without_duplicates() {
        let tree = json!({"truncated": true, "nodes": [
            {"pid": "#Pid<0.1.0>", "registeredName": null, "kind": "beamtalkSupervisor",
             "class": "Pool", "childCount": 2, "isSupervisor": true, "parentPid": null}
        ]});
        let (mut rows, truncated) = parse_process_tree(&tree).expect("a tree");
        assert!(truncated);
        assert_eq!(rows[0].pid.as_deref(), Some("<0.1.0>"));
        let children = json!({"truncated": false, "children": [
            {"label": "W", "className": "W", "kind": "beamtalkActor", "pid": "<0.2.0>",
             "registeredName": null, "childCount": 0, "isSupervisor": false, "handle": null}
        ]});
        let extra = parse_children(&children, "<0.1.0>").expect("children");
        merge_rows(&mut rows, extra.clone());
        merge_rows(&mut rows, extra);
        assert_eq!(rows.len(), 2);
        assert_eq!(rows[1].class.as_deref(), Some("W"));
        assert_eq!(rows[1].parent_pid.as_deref(), Some("<0.1.0>"));
    }

    #[test]
    fn a_child_the_snapshot_roots_takes_the_parent_the_children_reply_names() {
        let actors = [actor("Worker", 3)];
        let mut rows = vec![
            sup(2, "Named", None, 1),
            row(3, "Worker", Some(2)),
            sup(1, "Top", None, 1),
        ];
        assert_eq!(unlisted_supervisors(&rows), ["<0.1.0>"]);
        merge_rows(&mut rows, vec![sup(2, "Named", Some(1), 1)]);
        assert!(unlisted_supervisors(&rows).is_empty());
        assert_eq!(
            lines(&actors, &rows, false),
            [
                "  Top (<0.1.0>)",
                "    Named (<0.2.0>)",
                "      Worker (<0.3.0>)",
            ]
        );
    }

    #[test]
    fn one_of_something_is_singular() {
        let actors: Vec<ActorInfo> = (1..=3).map(|n| actor(&format!("C{n}"), n)).collect();
        let out = actor_tree_lines(&actors, &[], false, 2, OutputMode::Plain);
        assert_eq!(
            out[2],
            "  … and 1 more actor (`Node current actors` lists every actor)"
        );
        assert_eq!(
            lines(&[], &[sup(1, "Pool", None, 1)], true),
            ["  Pool (<0.1.0>) (1 child not listed)"]
        );
    }

    #[test]
    fn a_value_of_another_shape_is_not_a_tree() {
        assert!(parse_process_tree(&json!("42")).is_none());
        assert!(parse_process_tree(&json!({"nodes": [1]})).is_none());
    }
}
