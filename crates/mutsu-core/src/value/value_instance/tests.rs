//! Concurrency pins for the instance attribute cell — above all
//! [`crate::value::InstanceAttrs::commit_attrs_delta`], the commit that made a mutable native
//! method safe to run on an instance another thread is also mutating
//! (tokuhirom/mutsu#7923).

use super::*;

fn attrs() -> InstanceAttrs {
    InstanceAttrs::new(crate::sym!("T"), AttrMap::new(), 1, false)
}

/// The defect behind tokuhirom/mutsu#7923: a read-modify-write over the whole
/// attribute map discards whatever another thread committed in between.
/// `commit_attrs` loses it; `commit_attrs_delta` keeps it.
#[test]
fn delta_commit_keeps_a_concurrent_writers_key() {
    let cell = attrs();

    // Thread A reads the map...
    let working = cell.to_map();
    let before = working.bits_image();

    // ...thread B inserts `b` and commits while A is still working...
    cell.insert("b", Value::int(2));

    // ...and A commits its own insert of `a`.
    let mut updated = working;
    updated.insert("a", Value::int(1));
    cell.commit_attrs_delta(&before, &updated);

    assert_eq!(cell.as_map().get(crate::sym!("a")), Some(&Value::int(1)));
    assert_eq!(
        cell.as_map().get(crate::sym!("b")),
        Some(&Value::int(2)),
        "a key neither side touched must survive the commit"
    );

    // The whole-map replacement this replaced is what dropped `b`.
    let working = cell.to_map();
    cell.insert("c", Value::int(3));
    cell.commit_attrs(working);
    assert_eq!(cell.as_map().get(crate::sym!("c")), None);
}

/// A key the method genuinely removed is removed, and nothing else is.
#[test]
fn delta_commit_applies_removals() {
    let cell = attrs();
    cell.insert("keep", Value::int(1));
    cell.insert("drop", Value::int(2));

    let working = cell.to_map();
    let before = working.bits_image();
    let mut updated = working;
    updated.remove("drop");
    // Another thread adds a key after the snapshot.
    cell.insert("late", Value::int(3));
    cell.commit_attrs_delta(&before, &updated);

    assert_eq!(cell.as_map().get(crate::sym!("keep")), Some(&Value::int(1)));
    assert_eq!(cell.as_map().get(crate::sym!("drop")), None);
    assert_eq!(cell.as_map().get(crate::sym!("late")), Some(&Value::int(3)));
}

/// Both threads rewrote the same key: last commit wins, and the key the other
/// thread *added* still survives.
#[test]
fn delta_commit_last_writer_wins_on_a_contended_key() {
    let cell = attrs();
    cell.insert("x", Value::int(0));

    let working = cell.to_map();
    let before = working.bits_image();
    cell.insert("x", Value::int(9));
    cell.insert("other", Value::int(7));

    let mut updated = working;
    updated.insert("x", Value::int(1));
    cell.commit_attrs_delta(&before, &updated);

    assert_eq!(cell.as_map().get(crate::sym!("x")), Some(&Value::int(1)));
    assert_eq!(
        cell.as_map().get(crate::sym!("other")),
        Some(&Value::int(7))
    );
}

/// A handler that changed nothing must not write at all, so it cannot clobber
/// a concurrent writer even on a key it merely carried through.
#[test]
fn delta_commit_of_an_untouched_map_is_a_no_op() {
    let cell = attrs();
    cell.insert("x", Value::int(0));

    let working = cell.to_map();
    let before = working.bits_image();
    cell.insert("x", Value::int(5));
    cell.commit_attrs_delta(&before, &working);

    assert_eq!(cell.as_map().get(crate::sym!("x")), Some(&Value::int(5)));
}

/// Two threads hammering one cell through the delta commit: every key
/// inserted must be present at the end.
#[test]
fn delta_commit_survives_real_concurrency() {
    let cell = Arc::new(attrs());
    let threads: Vec<_> = (0..4)
        .map(|t| {
            let cell = Arc::clone(&cell);
            std::thread::spawn(move || {
                for i in 0..200 {
                    let working = cell.to_map();
                    let before = working.bits_image();
                    let mut updated = working;
                    updated.insert(format!("t{t}_{i}"), Value::int(i));
                    cell.commit_attrs_delta(&before, &updated);
                }
            })
        })
        .collect();
    for t in threads {
        t.join().unwrap();
    }
    for t in 0..4 {
        for i in 0..200 {
            assert!(
                cell.contains_key(format!("t{t}_{i}").as_str()),
                "lost t{t}_{i}"
            );
        }
    }
}

/// A lazy source that counts how often it is asked.
#[derive(Debug, Default)]
struct CountingSource(std::sync::atomic::AtomicUsize);

impl super::super::lazy_attrs::LazyAttrSource for CountingSource {
    fn materialize(&self) -> Vec<(&'static str, Value)> {
        self.0.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        vec![("lazy", Value::int(7)), ("eager", Value::int(0))]
    }
}

fn lazy_attrs(source: &Arc<CountingSource>) -> InstanceAttrs {
    let mut map = AttrMap::new();
    map.insert("eager", Value::int(1));
    InstanceAttrs::new_lazy(crate::sym!("T"), map, 2, source.clone())
}

fn calls(source: &Arc<CountingSource>) -> usize {
    source.0.load(std::sync::atomic::Ordering::SeqCst)
}

/// The deferred attributes appear on first access, once, and never
/// overwrite an attribute the object was built with.
#[test]
fn lazy_attributes_materialize_once_on_first_read() {
    let source = Arc::new(CountingSource::default());
    let obj = lazy_attrs(&source);
    assert_eq!(calls(&source), 0);
    // The GC's raw view does not materialize.
    assert!(obj.as_map_raw().get("lazy").is_none());
    assert_eq!(calls(&source), 0);
    assert_eq!(
        obj.as_map()
            .get(crate::sym!("lazy"))
            .map(|v| v.to_string_value()),
        Some("7".into())
    );
    assert_eq!(
        obj.as_map()
            .get(crate::sym!("eager"))
            .map(|v| v.to_string_value()),
        Some("1".into())
    );
    assert!(obj.contains_key("lazy"));
    assert_eq!(calls(&source), 1);
}

/// A write before any read still sees the deferred attributes afterwards.
#[test]
fn a_write_first_materializes_too() {
    let source = Arc::new(CountingSource::default());
    let obj = lazy_attrs(&source);
    obj.insert("other", Value::int(3));
    assert_eq!(calls(&source), 1);
    assert!(obj.as_map().get(crate::sym!("lazy")).is_some());
    assert!(obj.as_map().get(crate::sym!("other")).is_some());
}

/// An independent copy and a reblessed alias both carry the deferred
/// attributes.
#[test]
fn clone_and_rebless_carry_lazy_attributes() {
    let source = Arc::new(CountingSource::default());
    let obj = lazy_attrs(&source);
    let copy = obj.clone();
    assert!(copy.as_map().get(crate::sym!("lazy")).is_some());
    let source2 = Arc::new(CountingSource::default());
    let obj2 = crate::gc::Gc::new(lazy_attrs(&source2));
    let alias = InstanceAttrs::with_class(&obj2, crate::sym!("U"));
    assert!(alias.as_map().get(crate::sym!("lazy")).is_some());
    assert!(obj2.as_map().get(crate::sym!("lazy")).is_some());
    assert_eq!(calls(&source2), 1);
}

/// An alias node (ADR-19510 D1) reaches the owner's one cell and side state:
/// a write or a `WHICH` memo through either view is seen through the other,
/// and the alias keeps the owner alive after the owner's last handle drops.
#[test]
fn alias_forwards_to_its_owner() {
    let owner = crate::gc::Gc::new(attrs());
    let alias = crate::gc::Gc::new(InstanceAttrs::with_class(&owner, crate::sym!("U")));
    alias.insert("x", Value::int(1));
    assert_eq!(owner.as_map().get(crate::sym!("x")), Some(&Value::int(1)));
    owner.set_which_memo(Arc::from("T|1"));
    assert_eq!(alias.which_memo().as_deref(), Some("T|1"));
    assert_eq!(alias.class_name(), crate::sym!("U"));
    assert_eq!(owner.class_name(), crate::sym!("T"));
    // An alias of an alias still points at the owner.
    let alias2 = InstanceAttrs::with_class(&alias, crate::sym!("V"));
    assert!(std::ptr::eq(alias2.owner(), &*owner));
    drop(owner);
    assert_eq!(alias.as_map().get(crate::sym!("x")), Some(&Value::int(1)));
}

/// The DESTROY dedup table (ADR-19510 D4): an object's DESTROY fires once,
/// at the death of its last node, whichever of its fresh and rebuilt nodes
/// dies first.
#[test]
fn shared_id_destroy_fires_once_at_the_last_node() {
    // Ids far from the counter, so no other test's objects collide.
    let (a, b, c) = (u64::MAX - 101, u64::MAX - 102, u64::MAX - 103);

    // A fresh node, then a rebuild of it; the rebuild dies first.
    super::register_shared_id(a, true);
    assert!(!super::node_death_queues_destroy(a, true));
    assert!(super::node_death_queues_destroy(a, false));

    // The fresh node dies first: the rebuild fires.
    super::register_shared_id(b, true);
    assert!(!super::node_death_queues_destroy(b, false));
    assert!(super::node_death_queues_destroy(b, true));

    // Two nodes of a stable id with no fresh node: the last one fires.
    super::register_shared_id(c, false);
    super::register_shared_id(c, false);
    assert!(!super::node_death_queues_destroy(c, true));
    assert!(super::node_death_queues_destroy(c, true));
}
