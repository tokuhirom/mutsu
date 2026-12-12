//! Hash snapshots (ADR-18637 for hashes, #19975). A child of
//! `value::cell_snapshot`, so the CI Miri filter of that module runs the
//! threaded race below too.

use std::sync::atomic::Ordering;

use super::*;
use crate::gc::{Gc, Trace};
use crate::value::{ValueMap, container_lock::ContainerStructGuard};

fn hash_value(n: i64) -> Value {
    let map: ValueMap = (0..n).map(|i| (format!("k{i}"), Value::Int(i))).collect();
    Value::Hash(Gc::new(HashData::new(map)), false)
}

fn published(cell: &ContainerCell) -> bool {
    is_snapshot_word(cell.published.load(Ordering::Relaxed))
}

#[test]
fn a_hash_earns_a_snapshot_and_serves_present_keys() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let cell = ContainerCell::new(hash_value(4));
    cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
    assert!(published(&cell));
    assert!(matches!(cell.snapshot_key("k2"), Some(v) if v == Value::Int(2)));
    // A miss is the locked path's to answer (the hash's default).
    assert!(cell.snapshot_key("nope").is_none());
    // A hash snapshot answers no positional read, and an array one no key.
    assert!(cell.snapshot_element(0).is_none());
}

#[test]
fn a_write_to_the_hash_invalidates_the_snapshot() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let cell = ContainerCell::new(hash_value(4));
    cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
    assert!(cell.snapshot_key("k1").is_some());
    {
        let slot = cell.lock().unwrap();
        let ValueView::Hash(node) = slot.view() else {
            unreachable!()
        };
        // SAFETY: the test thread is the only one touching the node.
        let data = unsafe { crate::gc::gc_contents_mut(&node) };
        data.insert("k1".to_string(), Value::Int(10));
    }
    assert!(cell.snapshot_key("k1").is_none(), "stale snapshot served");
}

#[test]
fn a_copy_of_the_hash_does_not_share_its_version() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let cell = ContainerCell::new(hash_value(4));
    cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
    let slot = cell.lock().unwrap();
    let ValueView::Hash(node) = slot.view() else {
        unreachable!()
    };
    let copy = HashData::clone(&node);
    drop(slot);
    // Writing the copy is not a write to the snapshot's source.
    copy.note_mutable_access();
    assert!(cell.snapshot_key("k1").is_some());
}

#[test]
fn an_object_hash_publishes_nothing() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let mut data = HashData::new(ValueMap::default());
    data.key_type = Some("Any".to_string());
    let cell = ContainerCell::new(Value::Hash(Gc::new(data), false));
    cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
    assert!(!published(&cell));
}

#[test]
fn replacing_the_slot_with_another_hash_unlinks_the_snapshot() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let cell = ContainerCell::new(hash_value(2));
    cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
    assert!(published(&cell));
    *cell.lock().unwrap() = hash_value(3);
    assert!(!published(&cell));
    assert!(cell.snapshot_key("k0").is_none());
}

/// Readers on several threads race a writer that inserts (growing and
/// rehashing the table), overwrites and replaces the slot; Miri's race
/// detector checks the protocol (ADR-18637 §6.2). Kept small so it
/// interprets in seconds.
#[test]
fn threaded_key_readers_race_writes_and_republishes() {
    crate::value::container_lock::note_mutator_thread_spawned();
    let rounds = if cfg!(miri) { 20 } else { 2_000 };
    let cell = Gc::new(ContainerCell::new(hash_value(8)));
    std::thread::scope(|scope| {
        for _ in 0..2 {
            let cell = cell.clone();
            scope.spawn(move || {
                for i in 0..rounds {
                    let key = format!("k{}", i % 8);
                    if let Some(v) = cell.snapshot_key(&key) {
                        assert!(matches!(v.view(), ValueView::Int(_)));
                    } else {
                        cell.note_slow_indexed_read(crate::value::cell_snapshot_stats::Kind::Hash);
                    }
                }
            });
        }
        let writer = cell.clone();
        scope.spawn(move || {
            for i in 0..rounds {
                let _structure = ContainerStructGuard::acquire_for_celled(&writer);
                let mut slot = writer.lock().unwrap();
                if i % 7 == 0 {
                    *slot = hash_value(8);
                } else if let ValueView::Hash(node) = slot.view() {
                    // SAFETY: the stripes above exclude every other writer
                    // and the snapshot builders of this cell.
                    let data = unsafe { crate::gc::gc_contents_mut(&node) };
                    if i % 3 == 0 {
                        data.insert(format!("g{i}"), Value::Int(i as i64));
                    } else {
                        data.insert(format!("k{}", i % 8), Value::Int(i as i64));
                    }
                }
            }
        });
    });
}
