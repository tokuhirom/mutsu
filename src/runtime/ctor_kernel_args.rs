//! A construction kernel's view of a call's named arguments, and the key
//! sets kernels are memoized under (`runtime/ctor_kernel.rs`, #19399).
//!
//! A call passes its named arguments either as `Pair`s or, from a call site
//! that builds no Pairs, as parallel key and value slices. A kernel's key set
//! keeps each key both as text (what a Pair's key is compared against) and as
//! its interned [`Symbol`] (what a Pair-free call's key is compared against,
//! with no string compare).

use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// The most named arguments a kernel covers.
pub(super) const MAX_ARGS: usize = 32;

/// For each argument of a call, the index of its key in a kernel's key set.
pub(crate) type ArgOrder = [u8; MAX_ARGS];

/// A construction's named arguments: the call's `Pair`s, or (for a call
/// site that passes them without building Pairs) parallel key and value
/// slices.
#[derive(Clone, Copy)]
pub(crate) enum KernelArgs<'a> {
    Pairs(&'a [Value]),
    Kv(&'a [Symbol], &'a [Value]),
}

/// The key set one kernel is stored under, in argument order of the call
/// that built it.
pub(crate) struct KernelKeys {
    names: Box<[Box<str>]>,
    syms: Box<[Symbol]>,
}

impl KernelKeys {
    /// The key set of `args`, `None` when an argument is not a Pair.
    // Cost: O(a * l), a = arguments, l = key length (one intern each).
    pub(super) fn of(args: KernelArgs<'_>) -> Option<Self> {
        let names: Box<[Box<str>]> = (0..args.len())
            .map(|pos| args.key_owned(pos))
            .collect::<Option<_>>()?;
        let syms = names.iter().map(|n| Symbol::intern(n)).collect();
        Some(Self { names, syms })
    }

    /// The keys as text, in the order of the call that built the set.
    // Cost: O(1).
    pub(super) fn names(&self) -> &[Box<str>] {
        &self.names
    }

    /// Whether `args` carry exactly this key set (in any order: a `|%_`
    /// spread hands them over in hash order, which differs per call),
    /// recording in `order` which key each argument is. A repeated argument
    /// key never matches.
    // Cost: O(a * k), a = arguments, k = keys (symbol compares for a
    // Pair-free call, short string compares for Pairs; both are a
    // constructor call's handful).
    pub(super) fn match_args(&self, args: KernelArgs<'_>, order: &mut ArgOrder) -> bool {
        if self.names.len() != args.len() || args.len() > MAX_ARGS {
            return false;
        }
        let mut seen: u32 = 0;
        for (pos, slot) in order.iter_mut().enumerate().take(args.len()) {
            let Some(k) = self.key_index(args, pos) else {
                return false;
            };
            if seen & (1 << k) != 0 {
                return false;
            }
            seen |= 1 << k;
            *slot = k as u8;
        }
        true
    }

    /// The index in this key set of argument `pos`'s key.
    // Cost: O(k), k = keys.
    #[inline]
    fn key_index(&self, args: KernelArgs<'_>, pos: usize) -> Option<usize> {
        match args {
            KernelArgs::Pairs(pairs) => {
                let ValueView::Pair(key, _) = pairs.get(pos)?.view() else {
                    return None;
                };
                let key = key.as_str();
                self.names.iter().position(|k| &**k == key)
            }
            KernelArgs::Kv(names, _) => {
                let key = *names.get(pos)?;
                self.syms.iter().position(|&k| k == key)
            }
        }
    }
}

impl KernelArgs<'_> {
    // Cost: O(1).
    #[inline]
    pub(super) fn len(&self) -> usize {
        match self {
            Self::Pairs(args) => args.len(),
            Self::Kv(keys, _) => keys.len(),
        }
    }

    /// Argument `pos`'s key, owned.
    // Cost: O(l), l = the key's length.
    fn key_owned(&self, pos: usize) -> Option<Box<str>> {
        match self {
            Self::Pairs(args) => match args.get(pos)?.view() {
                ValueView::Pair(key, _) => Some(Box::from(key.as_str())),
                _ => None,
            },
            Self::Kv(names, _) => Some(Box::from(names.get(pos)?.as_str())),
        }
    }

    /// Argument `pos`'s value (the Pair's value half).
    // Cost: O(1), a refcount bump.
    #[inline]
    pub(super) fn value(&self, pos: usize) -> Option<Value> {
        match self {
            Self::Pairs(args) => match args.get(pos)?.view() {
                ValueView::Pair(_, value) => Some(value.clone()),
                _ => None,
            },
            Self::Kv(_, values) => values.get(pos).cloned(),
        }
    }
}
