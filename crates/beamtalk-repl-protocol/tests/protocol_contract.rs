// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What `PROTOCOL_VERSION` promises (BT-7416): a client connects to a workspace
//! of another build if both say the same number, so within one number the
//! requests and the replies may only grow.
//!
//! `fixtures/protocol_contract.json` holds the number and what it stands for:
//! per op its access class and parameters, and per example frame the type of
//! every field. It is compared here with what the code does today, which the
//! op table, the example payloads and the handshake corpus say (each of them is
//! pinned to the Erlang server by a test of its own).
//!
//! * Compatible: a new op, a new optional parameter, a new field. The contract
//!   records it: `just bless-protocol-contract`.
//! * Anything else needs another `PROTOCOL_VERSION`; blessing refuses until then.
//!
//! `docs/repl-protocol.md` § "The protocol number" has the rules in words.

use std::collections::{BTreeMap, BTreeSet};
use std::path::PathBuf;

use beamtalk_repl_protocol::handshake::PROTOCOL_VERSION;
use serde::{Deserialize, Serialize};
use serde_json::Value;

const FIXTURES: &str = "runtime/apps/beamtalk_workspace/test/fixtures";
const CONTRACT: &str = "crates/beamtalk-repl-protocol/tests/fixtures/protocol_contract.json";

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
struct Contract {
    protocol: String,
    ops: BTreeMap<String, Op>,
    /// Example frame to field path to the types seen there.
    frames: BTreeMap<String, Fields>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
struct Op {
    access: String,
    required: BTreeSet<String>,
    optional: BTreeSet<String>,
}

/// `value.rows[].name` to `null|string`.
type Fields = BTreeMap<String, String>;

fn path(rel: &str) -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!().join(rel)
}

fn read(rel: &str) -> Value {
    let text = std::fs::read_to_string(path(rel)).unwrap_or_else(|e| panic!("read {rel}: {e}"));
    serde_json::from_str(&text).unwrap_or_else(|e| panic!("parse {rel}: {e}"))
}

/// Add the type of `value` and of everything in it to `found`.
fn collect(at: &str, value: &Value, found: &mut BTreeMap<String, BTreeSet<&'static str>>) {
    let kind = match value {
        Value::Null => "null",
        Value::Bool(_) => "boolean",
        Value::Number(_) => "number",
        Value::String(_) => "string",
        Value::Array(items) => {
            for item in items {
                collect(&format!("{at}[]"), item, found);
            }
            "array"
        }
        Value::Object(fields) => {
            for (name, field) in fields {
                let dot = if at.is_empty() { "" } else { "." };
                collect(&format!("{at}{dot}{name}"), field, found);
            }
            "object"
        }
    };
    if !at.is_empty() {
        found.entry(at.to_string()).or_default().insert(kind);
    }
}

fn fields_of(frame: &Value) -> Fields {
    let mut found = BTreeMap::new();
    collect("", frame, &mut found);
    found
        .into_iter()
        .map(|(at, kinds)| (at, kinds.into_iter().collect::<Vec<_>>().join("|")))
        .collect()
}

/// The contract that the code has today.
fn current() -> Contract {
    let names = |entry: &Value, key: &str| -> BTreeSet<String> {
        serde_json::from_value(entry[key].clone()).unwrap_or_else(|e| panic!("{key}: {e}"))
    };
    let text = |value: &Value| value.as_str().expect("a string").to_string();
    let table = read(&format!("{FIXTURES}/repl_op_table.json"));
    let ops = table.as_array().expect("op table").iter().map(|entry| {
        let op = Op {
            access: text(&entry["access"]),
            required: names(entry, "params"),
            optional: names(entry, "optional"),
        };
        (text(&entry["op"]), op)
    });
    let payloads = read(&format!("{FIXTURES}/repl_op_payloads.json"));
    let replies = payloads["payloads"].as_object().expect("payloads").iter();
    let replies = replies.map(|(id, p)| (id.clone(), fields_of(&p["response"])));
    let corpus = read(&format!("{FIXTURES}/ws_auth_handshake_wire_corpus.json"));
    let handshake = corpus.as_array().expect("handshake corpus").iter();
    let handshake = handshake.map(|e| {
        let id = format!("handshake: {}", text(&e["id"]));
        (id, fields_of(&e["frame"]))
    });
    Contract {
        protocol: PROTOCOL_VERSION.to_string(),
        ops: ops.collect(),
        frames: replies.chain(handshake).collect(),
    }
}

fn kinds(types: &str) -> BTreeSet<&str> {
    types.split('|').collect()
}

/// What of `now` a client or a workspace that keeps to `promised` can't cope with.
fn incompatible(promised: &Contract, now: &Contract) -> Vec<String> {
    let mut broken = Vec::new();
    for (name, old) in &promised.ops {
        let Some(new) = now.ops.get(name) else {
            broken.push(format!("op `{name}` is gone"));
            continue;
        };
        if old.access != new.access {
            broken.push(format!(
                "op `{name}` needs {} access instead of {}",
                new.access, old.access
            ));
        }
        for param in new.required.difference(&old.required) {
            broken.push(format!("op `{name}` requires `{param}`, which it didn't"));
        }
        for param in old.required.difference(&new.required) {
            // A newer client leaves it out, and an older workspace refuses that.
            broken.push(format!("op `{name}` no longer requires `{param}`"));
        }
        for param in old.optional.difference(&new.optional) {
            if !new.required.contains(param) {
                broken.push(format!("op `{name}` no longer takes `{param}`"));
            }
        }
    }
    for (id, old) in &promised.frames {
        let Some(new) = now.frames.get(id) else {
            broken.push(format!("the example `{id}` is gone"));
            continue;
        };
        for (field, was) in old {
            match new.get(field) {
                None => broken.push(format!("`{id}`: the field `{field}` is gone")),
                // An example that has only `null` says nothing about the type.
                Some(is) if was != "null" && !kinds(is).is_subset(&kinds(was)) => {
                    broken.push(format!("`{id}`: the field `{field}` is {is}, not {was}"));
                }
                Some(_) => {}
            }
        }
    }
    broken
}

/// `promised` with what `now` adds. A field keeps every type it ever had.
fn grown(promised: &Contract, now: &Contract) -> Contract {
    let mut all = now.clone();
    for (id, old) in &promised.frames {
        let Some(new) = all.frames.get_mut(id) else {
            continue;
        };
        for (field, was) in old {
            if let Some(is) = new.get_mut(field) {
                *is = kinds(is)
                    .union(&kinds(was))
                    .copied()
                    .collect::<Vec<_>>()
                    .join("|");
            }
        }
    }
    all
}

/// The contract to write, or what forbids it.
fn blessed(promised: &Contract, now: &Contract) -> Result<Contract, Vec<String>> {
    if promised.protocol != now.protocol {
        return Ok(now.clone());
    }
    let broken = incompatible(promised, now);
    if broken.is_empty() {
        Ok(grown(promised, now))
    } else {
        Err(broken)
    }
}

const HOW_TO_BLESS: &str = "just bless-protocol-contract";

#[test]
fn the_protocol_number_changes_with_an_incompatible_contract() {
    let now = current();
    let promised: Contract =
        serde_json::from_value(read(CONTRACT)).expect("the contract has its form");
    let next = blessed(&promised, &now).unwrap_or_else(|broken| {
        panic!(
            "Clients and workspaces of other builds rely on protocol {PROTOCOL_VERSION}, and this \
             breaks them:\n  {}\nKeep the old form beside the new one (a new op, an optional \
             parameter, a new field), or raise PROTOCOL_VERSION: beamtalk.hrl, handshake.rs and \
             workspaceClient.ts, then `{HOW_TO_BLESS}`. A higher number locks every client out \
             of the workspaces that run now. See docs/repl-protocol.md, \"The protocol number\".",
            broken.join("\n  ")
        )
    });
    if next == promised {
        return;
    }
    assert!(
        std::env::var_os("BEAMTALK_BLESS_PROTOCOL_CONTRACT").is_some(),
        "{} Record it in {CONTRACT}: `{HOW_TO_BLESS}`",
        if promised.protocol == now.protocol {
            "The protocol has grown, which is fine."
        } else {
            "PROTOCOL_VERSION is new. What it stands for is not recorded yet."
        }
    );
    let text = serde_json::to_string_pretty(&next).expect("contract to JSON");
    std::fs::write(path(CONTRACT), text + "\n").expect("write the contract");
}

/// The contract with one change made to it.
fn changed(change: impl FnOnce(&mut Contract)) -> Contract {
    let mut contract = current();
    change(&mut contract);
    contract
}

#[test]
fn growing_is_compatible() {
    let now = changed(|c| {
        let eval = c.ops["eval"].clone();
        c.ops.insert("brand-new".into(), eval);
        let eval = c.ops.get_mut("eval").unwrap();
        eval.optional.insert("brand_new".into());
        let reply = c.frames.get_mut("eval").unwrap();
        reply.insert("brand_new".into(), "string".into());
    });
    assert_eq!(incompatible(&current(), &now), Vec::<String>::new());
    assert_eq!(blessed(&current(), &now), Ok(now));
}

#[test]
fn everything_else_is_incompatible() {
    type Change = fn(&mut Contract);
    let changes: [(&str, Change); 8] = [
        ("op `complete` is gone", |c| {
            c.ops.remove("complete");
        }),
        ("op `complete` requires `brand_new`", |c| {
            let op = c.ops.get_mut("complete").unwrap();
            op.required.insert("brand_new".into());
        }),
        ("op `eval` no longer requires `code`", |c| {
            let op = c.ops.get_mut("eval").unwrap();
            op.required.remove("code");
            op.optional.insert("code".into());
        }),
        ("op `eval` no longer takes `trace`", |c| {
            c.ops.get_mut("eval").unwrap().optional.remove("trace");
        }),
        ("op `complete` needs save access instead of read", |c| {
            c.ops.get_mut("complete").unwrap().access = "save".into();
        }),
        ("the field `completions` is gone", |c| {
            c.frames.get_mut("complete").unwrap().remove("completions");
        }),
        ("the field `status[]` is null|string, not string", |c| {
            let reply = c.frames.get_mut("complete").unwrap();
            reply.insert("status[]".into(), "null|string".into());
        }),
        ("the example `handshake: auth_ok` is gone", |c| {
            c.frames.remove("handshake: auth_ok");
        }),
    ];
    for (what, change) in changes {
        let mut now = changed(change);
        let broken = blessed(&current(), &now).expect_err(what);
        assert!(
            broken.len() == 1 && broken[0].contains(what),
            "{what}: {broken:?}"
        );
        // With another number it is what the new number stands for.
        now.protocol = "another".to_string();
        assert_eq!(blessed(&current(), &now), Ok(now));
    }
}

#[test]
fn a_field_keeps_the_types_it_had() {
    let with = |types: &str| {
        let types = types.to_string();
        changed(|c| {
            let reply = c.frames.get_mut("eval").unwrap();
            reply.insert("sometimes".into(), types);
        })
    };
    // The workspaces that run still send null, although the examples don't.
    let both = with("null|string");
    assert_eq!(blessed(&both, &with("string")), Ok(both.clone()));
    assert_eq!(blessed(&with("null"), &with("string")), Ok(both));
}
