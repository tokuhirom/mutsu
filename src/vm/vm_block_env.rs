//! Block-scope env tiers (#9170).
//!
//! A lexical block used to save its env on entry (`self.env().clone()`, an
//! `Arc` bump that the block's first by-name write turned into an O(v) deep
//! copy) and, on exit, walk the *whole* current env against the saved copy to
//! decide what propagates. Both halves scaled with the number of names visible
//! in the enclosing scope rather than with what the block did.
//!
//! Instead the block now runs over a tier of its own ([`Env::open_block_tier`]):
//! its writes land in an initially empty overlay chained over the untouched
//! enclosing env, and the exit reads back only that overlay. When the tier
//! cannot be used (the chain is already at its depth cap), or the block body
//! replaced the env wholesale (a flatten, an unrelated env swap), the exit sees
//! the whole current env instead — exactly what it walked before — so the
//! fallback is the old behavior, not a guess.

use super::*;
use crate::env::{BlockTier, Env};

/// What a block saved of the env on entry. See [`Interpreter::open_block_env_tier`].
pub(crate) enum BlockEnvSave {
    /// The block runs over a tier of its own, chained over this enclosing env.
    Tier(std::sync::Arc<Env>),
    /// No tier (chain at its depth cap): a plain copy of the entry env.
    Whole(Env),
}

/// The env a block leaves behind, split for its exit merge.
pub(crate) struct ClosedBlockEnv {
    /// The enclosing env as it was on entry, to merge the block's writes into.
    pub(crate) base: Env,
    /// Every binding the block may have written. For a tier this is exactly its
    /// overlay; on the fallback path it is the whole current env.
    pub(crate) writes: BlockWrites,
    /// Keys the block removed that `base` still binds (tier path only; on the
    /// fallback path a removal is simply absent from `writes`).
    pub(crate) removed: Option<rustc_hash::FxHashSet<Symbol>>,
}

pub(crate) enum BlockWrites {
    Tier(std::sync::Arc<crate::env::Tier>),
    Whole(Env),
}

impl BlockWrites {
    /// Every binding the block may have written.
    ///
    /// On the fallback path the whole current env is handed back, and that
    /// env is usually a flatten the block body ran (a constructor or a full
    /// method dispatch collapses the scoped chain). A flatten merges every
    /// enclosing tier into one map, including bindings that only a capture or
    /// a caller's tier made visible, such as a caller's `:$xml` cell. Such a
    /// flatten carries the collapsed tier's own writes as a log
    /// (`Env::collapsed_frame_wrote`), and the collapsed tier is this block's.
    /// So the log decides: a name it says the block never wrote is not a
    /// write, and must not be copied into the enclosing frame (#22018). An
    /// env without a log answers every binding, as before.
    // Cost: O(1) per element for a tier; one log probe per binding on the
    // fallback path.
    pub(crate) fn iter(&self) -> BlockWritesIter<'_> {
        match self {
            BlockWrites::Tier(tier) => BlockWritesIter::Tier(tier.iter()),
            BlockWrites::Whole(env) => BlockWritesIter::Whole(env, env.iter()),
        }
    }

    /// Whether the block wrote `key`; on the fallback path, whether the whole
    /// current env binds it and its write log (if any) names it.
    // Cost: O(1) for a tier; a chain walk on the fallback path.
    pub(crate) fn contains_key(&self, key: Symbol) -> bool {
        match self {
            BlockWrites::Tier(tier) => tier.contains_key(&key),
            BlockWrites::Whole(env) => {
                env.contains_key_sym(key) && env.collapsed_frame_wrote(key) != Some(false)
            }
        }
    }
}

/// [`BlockWrites::iter`].
pub(crate) enum BlockWritesIter<'a> {
    Tier(std::collections::hash_map::Iter<'a, Symbol, Value>),
    Whole(&'a Env, std::collections::hash_map::Iter<'a, Symbol, Value>),
}

impl<'a> Iterator for BlockWritesIter<'a> {
    type Item = (&'a Symbol, &'a Value);

    // Cost: O(1) amortized per yielded binding.
    fn next(&mut self) -> Option<Self::Item> {
        match self {
            BlockWritesIter::Tier(it) => it.next(),
            BlockWritesIter::Whole(env, it) => {
                it.find(|(k, _)| env.collapsed_frame_wrote(**k) != Some(false))
            }
        }
    }
}

impl Interpreter {
    /// Preserve an enclosing slot that a CONTROL handler wrote while a block
    /// declared a same-named shadow. The block's name-keyed env contains the
    /// shadow, so its exit must use the exact installing slot instead.
    pub(super) fn retain_inline_handler_slot_write(
        &self,
        restored_env: &mut Env,
        name: &str,
        slot: usize,
        entry_gen: u64,
    ) -> bool {
        if self
            .control
            .inline_slot_writes
            .get(&(self.locals.base() + slot))
            .is_some_and(|&write_gen| write_gen > entry_gen)
        {
            restored_env.insert(name.to_string(), self.locals[slot].clone());
            return true;
        }
        false
    }

    /// Enter a block's env scope: run what follows over a fresh tier chained
    /// over the current env. Pair with [`Self::close_block_env_tier`].
    // Cost: O(1) (an `Env` handle clone and one `Arc` allocation).
    pub(crate) fn open_block_env_tier(&mut self) -> BlockEnvSave {
        let entry = self.env().clone();
        match Env::open_block_tier(entry) {
            Ok((child, parent)) => {
                *self.env_mut() = child;
                BlockEnvSave::Tier(parent)
            }
            Err(entry) => BlockEnvSave::Whole(entry),
        }
    }

    /// Leave a block's env scope opened by [`Self::open_block_env_tier`], taking
    /// the current env out. The caller merges `writes` into `base` and installs
    /// the result.
    // Cost: O(1) when the tier is intact and nothing else holds the enclosing
    // env; O(v) on the fallback path (the whole env is handed back as writes).
    pub(crate) fn close_block_env_tier(&mut self, save: BlockEnvSave) -> ClosedBlockEnv {
        let current = std::mem::replace(self.env_mut(), Env::empty_placeholder());
        match save {
            BlockEnvSave::Tier(parent) => match current.close_block_tier(parent) {
                Ok(BlockTier {
                    overlay,
                    tombstones,
                    parent,
                }) => ClosedBlockEnv {
                    base: parent,
                    writes: BlockWrites::Tier(overlay),
                    removed: tombstones,
                },
                Err(replaced) => {
                    let (current, parent) = *replaced;
                    ClosedBlockEnv {
                        base: parent,
                        writes: BlockWrites::Whole(current),
                        removed: None,
                    }
                }
            },
            BlockEnvSave::Whole(saved) => ClosedBlockEnv {
                base: saved,
                writes: BlockWrites::Whole(current),
                removed: None,
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::BlockWrites;
    use crate::env::Env;
    use crate::symbol::Symbol;
    use crate::value::Value;

    fn names(writes: &BlockWrites) -> Vec<String> {
        let mut names: Vec<String> = writes.iter().map(|(k, _)| k.resolve()).collect();
        names.sort();
        names
    }

    /// A block whose body flattened the env (a constructor, a full method
    /// dispatch) hands the whole flat env back. Only the names the block's
    /// tier wrote, before or after the flatten, are its writes: a binding the
    /// flatten merged in from an enclosing tier (a caller's `:$xml` cell in
    /// DOM::Tiny's grammar action) is not, so the exit does not copy it into
    /// the enclosing frame (#22018).
    #[test]
    fn a_flattened_block_env_answers_only_the_block_writes() {
        let mut enclosing = Env::new();
        enclosing.insert("xml".into(), Value::int(1));
        let (mut block, _parent) = Env::open_block_tier(enclosing).ok().expect("a tier");
        block.insert("mine".into(), Value::int(2));
        let mut flat = block.flattened_for_frame();
        flat.insert("later".into(), Value::int(3));

        let writes = BlockWrites::Whole(flat);
        assert_eq!(names(&writes), ["later", "mine"]);
        assert!(writes.contains_key(Symbol::intern("mine")));
        assert!(!writes.contains_key(Symbol::intern("xml")));
    }

    /// An env with no write log (the depth-cap path saved a plain copy) still
    /// answers every binding, as before.
    #[test]
    fn an_unlogged_block_env_answers_every_binding() {
        let mut env = Env::new();
        env.insert("a".into(), Value::int(1));
        env.insert("b".into(), Value::int(2));
        let writes = BlockWrites::Whole(env);
        assert_eq!(names(&writes), ["a", "b"]);
    }
}
