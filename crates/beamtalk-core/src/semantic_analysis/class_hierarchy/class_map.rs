// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `ClassHierarchy` class map, with every read recorded (BT-4586).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The map is wrapped so that no read can bypass the per-file consulted-surface
//! recorder ([`crate::semantic_analysis::consulted`]): by-name reads record the
//! name, whole-map reads record a scan. Writes (`insert`, `get_mut`, `remove`,
//! `entry`, …) are not recorded. [`ClassMap::iter_unrecorded`] exists only for
//! hierarchy *construction* passes (selector-index rebuilds, merges) that read
//! the map in order to write it.

use super::ClassInfo;
use crate::semantic_analysis::consulted::{ScanKind, record_name, record_scan};
use ecow::EcoString;
use std::collections::HashMap;
use std::sync::Arc;

/// The classes by name.
///
/// Each entry is an `Arc<ClassInfo>`, so cloning the map is a pointer copy per
/// class rather than a deep copy, and a write ([`Self::get_mut`],
/// [`Self::iter_mut_where`]) copies only the entry it touches (`Arc::make_mut`). The
/// LSP derives a per-file hierarchy that differs from the project one in a few
/// methods' inferred return types; that derivation shares every other class
/// (BT-6041).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(super) struct ClassMap(HashMap<EcoString, Arc<ClassInfo>>);

impl From<HashMap<EcoString, ClassInfo>> for ClassMap {
    fn from(map: HashMap<EcoString, ClassInfo>) -> Self {
        Self(map.into_iter().map(|(k, v)| (k, Arc::new(v))).collect())
    }
}

impl ClassMap {
    /// By-name read: records `name`.
    pub(super) fn get(&self, name: &str) -> Option<&ClassInfo> {
        record_name(name);
        self.0.get(name).map(AsRef::as_ref)
    }

    /// By-name read: records `name`.
    pub(super) fn contains_key(&self, name: &str) -> bool {
        record_name(name);
        self.0.contains_key(name)
    }

    /// Construction-time read of one entry; **not recorded** (see
    /// [`Self::iter_unrecorded`]).
    pub(super) fn get_unrecorded(&self, name: &str) -> Option<&ClassInfo> {
        self.0.get(name).map(AsRef::as_ref)
    }

    /// Construction-time membership test; **not recorded** (see
    /// [`Self::iter_unrecorded`]).
    pub(super) fn contains_key_unrecorded(&self, name: &str) -> bool {
        self.0.contains_key(name)
    }

    /// Whole-map read: records a scan.
    pub(super) fn iter(&self) -> impl ExactSizeIterator<Item = (&EcoString, &ClassInfo)> {
        record_scan(ScanKind::Classes);
        self.iter_unrecorded()
    }

    /// Whole-map read of the shared entries: records a scan.
    pub(super) fn iter_shared(&self) -> impl Iterator<Item = (&EcoString, &Arc<ClassInfo>)> {
        record_scan(ScanKind::Classes);
        self.0.iter()
    }

    /// Whole-map read: records a scan.
    pub(super) fn keys(&self) -> std::collections::hash_map::Keys<'_, EcoString, Arc<ClassInfo>> {
        record_scan(ScanKind::Classes);
        self.0.keys()
    }

    /// Construction-time read of the whole map; **not recorded**. Only for
    /// passes that read the map in order to rebuild or merge into it.
    pub(super) fn iter_unrecorded(
        &self,
    ) -> impl ExactSizeIterator<Item = (&EcoString, &ClassInfo)> {
        self.0.iter().map(|(k, v)| (k, v.as_ref()))
    }

    // Writes: not recorded.

    pub(super) fn get_mut(&mut self, name: &str) -> Option<&mut ClassInfo> {
        self.0.get_mut(name).map(Arc::make_mut)
    }

    /// Replaces the entry for `name`. The previous entry is handed back as
    /// the shared `Arc`, not unwrapped, so a caller that drops it does not
    /// deep-copy a `ClassInfo` that something else still shares.
    pub(super) fn insert(&mut self, name: EcoString, info: ClassInfo) -> Option<Arc<ClassInfo>> {
        self.0.insert(name, Arc::new(info))
    }

    /// Inserts `info` under `name` unless the name is taken; whether it did.
    pub(super) fn insert_if_vacant(&mut self, name: EcoString, info: ClassInfo) -> bool {
        match self.0.entry(name) {
            std::collections::hash_map::Entry::Vacant(e) => {
                e.insert(Arc::new(info));
                true
            }
            std::collections::hash_map::Entry::Occupied(_) => false,
        }
    }

    /// [`Self::insert_if_vacant`] for an entry that is already shared: the
    /// stored entry is another pointer to `info`, not a copy.
    pub(super) fn insert_shared_if_vacant(
        &mut self,
        name: EcoString,
        info: Arc<ClassInfo>,
    ) -> bool {
        match self.0.entry(name) {
            std::collections::hash_map::Entry::Vacant(e) => {
                e.insert(info);
                true
            }
            std::collections::hash_map::Entry::Occupied(_) => false,
        }
    }

    /// Construction-time read of the shared entry; **not recorded** (see
    /// [`Self::iter_unrecorded`]).
    pub(super) fn get_arc_unrecorded(&self, name: &str) -> Option<&Arc<ClassInfo>> {
        self.0.get(name)
    }

    /// Removes `name`'s entry, handing back the shared `Arc` (see [`Self::insert`]).
    pub(super) fn remove(&mut self, name: &str) -> Option<Arc<ClassInfo>> {
        self.0.remove(name)
    }

    /// The entries for which `keep` holds, mutably. `keep` sees the entry
    /// before it is copied: only a selected entry that is still shared with
    /// another hierarchy is deep-copied (`Arc::make_mut`), so skipping the
    /// shared builtins costs nothing.
    pub(super) fn iter_mut_where<'a>(
        &'a mut self,
        mut keep: impl FnMut(&EcoString, &ClassInfo) -> bool + 'a,
    ) -> impl Iterator<Item = (&'a EcoString, &'a mut ClassInfo)> {
        self.0
            .iter_mut()
            .filter(move |(k, v)| keep(k, v))
            .map(|(k, v)| (k, Arc::make_mut(v)))
    }
}
