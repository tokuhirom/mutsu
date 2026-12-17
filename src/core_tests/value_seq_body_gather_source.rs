//! The tests of `mutsu_core::value::seq_body::gather_source` that run the interpreter, kept on this
//! side of the crate boundary (ADR-22524).

use crate::core_ext::LazyListLazyPipeCtorsExt;
use crate::value::Value;
use crate::value::seq_body::{SeqBody, SeqSource};

/// A gather read one element at a time asks its coroutine only for the
/// new element and appends it, so n reads copy O(n) elements, not O(n^2).
#[test]
fn a_gather_prefix_pull_appends_only_the_new_window() {
    let pipe =
        crate::value::LazyList::new_index_pipe(Value::int(0), crate::value::IndexTransform::Flat);
    let list = Value::lazy_list(crate::gc::Gc::new(pipe));
    let body = SeqBody::deferred(SeqSource::Gather(list));
    let mut requested = 0;
    for needed in 1..=1000 {
        body.extend_gather_prefix(needed, |_, from, needed| {
            requested += needed - from;
            Ok((from..needed).map(|i| Value::int(i as i64)).collect())
        })
        .unwrap();
    }
    assert_eq!(requested, 1000, "each read pulls only its new element");
    let live = body.live_generation();
    assert_eq!(live.len(), 1000);
    assert!(
        live.iter()
            .enumerate()
            .all(|(i, v)| *v == Value::int(i as i64))
    );
    assert!(body.is_gather_source(), "the gather is not exhausted yet");

    // A short window means the coroutine finished.
    body.extend_gather_prefix(1002, |_, from, _| Ok(vec![Value::int(from as i64)]))
        .unwrap();
    assert_eq!(body.live_generation().len(), 1001);
    assert!(!body.is_gather_source());
}
