//! The outer lexicals of code a slang action compiles at parse time
//! (ADR-19959 §7.2, mechanism A).
//!
//! A block a slang action builds from the unit's code (`.meta-object` of a
//! `RakuAST::Block` or `Sub`) names variables an enclosing scope of the
//! production declares. Rakudo resolves such an un-cloned code object's outer
//! lexicals at call time through its outer's latest frame. mutsu gives each
//! such declaration a key -- the unit's source file and the start offset of
//! the declaring statement -- and:
//!
//! - the minted code asks for the key ([`request`]); the unit's compile emits
//!   `OpCode::PublishOuterVar` after a requested declaration, which hands the
//!   variable's container, a shared cell, to [`publish`] each time the
//!   declaration runs, so the latest frame's container wins, per thread (a
//!   frame belongs to the thread that entered it);
//! - the minted code binds its variable to [`current`] on every call: the
//!   latest published container, or, before the outer scope has run on this
//!   thread, one container per key that stands for the variable's static
//!   (parse-time) value, as rakudo falls back to the outer's static frame.

use crate::symbol::Symbol;
use crate::value::Value;
use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{LazyLock, RwLock};

/// A declaration: the unit's source file and its statement's start offset.
type Key = (Symbol, u32);

/// The declarations minted code asked for, with the sigiled variable name.
static REQUESTS: LazyLock<RwLock<HashMap<Key, Symbol>>> =
    LazyLock::new(|| RwLock::new(HashMap::new()));

/// Whether [`REQUESTS`] holds anything: every compiled declaration asks, so
/// the common case stays one relaxed load.
static ANY_REQUEST: AtomicBool = AtomicBool::new(false);

thread_local! {
    /// The latest container each requested declaration published on this
    /// thread.
    static PUBLISHED: RefCell<HashMap<Key, Value>> = RefCell::new(HashMap::new());
    /// The container standing for a declaration whose scope has not run on
    /// this thread yet.
    static STATIC: RefCell<HashMap<Key, Value>> = RefCell::new(HashMap::new());
}

/// Ask for the declaration of `name` at `from` in `file`: the unit's compile
/// publishes its container.
// Cost: O(1) expected.
pub(crate) fn request(file: Symbol, from: u32, name: &str) {
    if let Ok(mut requests) = REQUESTS.write() {
        requests.insert((file, from), Symbol::intern(name));
        ANY_REQUEST.store(true, Ordering::Relaxed);
    }
}

/// Whether some minted code asked for the declaration of `name` at `from` in
/// `file`.
// Cost: O(1) expected; one relaxed load when nothing was asked for.
pub(crate) fn requested(file: Symbol, from: u32, name: &str) -> bool {
    if !ANY_REQUEST.load(Ordering::Relaxed) {
        return false;
    }
    REQUESTS
        .read()
        .ok()
        .and_then(|requests| requests.get(&(file, from)).copied())
        .is_some_and(|asked| asked.with_str(|asked| asked == name))
}

/// Record `cell`, the container a run of the declaration at `from` in `file`
/// just made, as the latest one on this thread.
// Cost: O(1) expected.
pub(crate) fn publish(file: Symbol, from: u32, cell: Value) {
    PUBLISHED.with(|published| published.borrow_mut().insert((file, from), cell));
}

/// The container the declaration at `from` in `file` stands for on this
/// thread: the latest one a run of it published, else the one for its static
/// value, made by `make_static` the first time.
// Cost: O(1) expected, plus `make_static` once per declaration and thread.
pub(crate) fn current(file: Symbol, from: u32, make_static: impl FnOnce() -> Value) -> Value {
    if let Some(cell) = PUBLISHED.with(|published| published.borrow().get(&(file, from)).cloned()) {
        return cell;
    }
    STATIC.with(|statics| {
        statics
            .borrow_mut()
            .entry((file, from))
            .or_insert_with(make_static)
            .clone()
    })
}
