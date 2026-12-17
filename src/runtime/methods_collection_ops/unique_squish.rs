use super::*;
use crate::runtime::utils::IdentityIndex;
use crate::value::types::is_stash_class_name;
use crate::value::{DistinctMode, DistinctState};

/// Read a `:as(...)` / `:with(...)` adverb argument regardless of Pair
/// flavour (ADR-0021 P3a prep): these are always written as literal named
/// colonpairs today, arriving as the named flavour, but the check should
/// not assume that stays true forever — a positional-flavour Pair with a
/// matching `Str` key is treated identically.
fn adverb_pair(arg: &Value) -> Option<(String, &Value)> {
    match arg.view() {
        ValueView::Pair(key, value) => Some((key.clone(), value)),
        ValueView::ValuePair(key, value) => match key.view() {
            ValueView::Str(s) => Some((s.to_string(), value)),
            _ => None,
        },
        _ => None,
    }
}

/// `.cache` an `:as`-produced needle when it is a `Seq`.
///
/// A `:as` mapper may hand back a `Seq` (`:as(*.map(&[~]))`), and `unique` /
/// `repeated` compare each needle against EVERY needle seen so far. `:with`
/// comparators such as `&[eqv]` CONSUME a `Seq` operand (measured against
/// `raku`: `my $a = (1,2).Seq; &[eqv]($a, $b); $a.List` throws
/// `X::Seq::Consumed`), so an un-cached needle dies on its second use. Rakudo
/// caches it — that is exactly what `roast/S32-list/unique.t`'s "Seq as the
/// result of an :as caches the Seq" pins. `.cache` does not force a deferred
/// body, so an infinite `:as` result stays lazy.
///
/// `squish` deliberately does NOT get this: it keeps only the PREVIOUS
/// needle, and rakudo never cached it there. Measured — with a `Seq`-valued
/// `:as` and `:with(&[eqv])`, `raku`'s `unique` and `repeated` both answer
/// while its `squish` throws `X::Seq::Consumed`, because the middle needle is
/// used once as the right operand and again as the left one.
fn cache_seq_needle(key: Value) -> Value {
    if matches!(key.view(), ValueView::Seq(_))
        && let Some(Ok(cached)) = crate::builtins::native_method_0arg(&key, Symbol::intern("cache"))
    {
        return cached;
    }
    key
}

/// The identity test `unique` / `repeated` use for their default (no `:with`)
/// comparison. Lifted out of both loops so the two cannot drift apart, and so
/// [`IdentityIndex::contains_by`] narrows the scan under exactly this rule.
fn dispatch_keys_same(seen: &Value, key: &Value) -> bool {
    if let (
        ValueView::Instance {
            class_name: seen_class,
            id: seen_id,
            ..
        },
        ValueView::Instance {
            class_name: key_class,
            id: key_id,
            ..
        },
    ) = (seen.view(), key.view())
    {
        // Some instances still use placeholder id=0; treat those as
        // distinct for unique's default identity semantics.
        if seen_id == 0
            && key_id == 0
            && seen_class == key_class
            && !is_stash_class_name(seen_class.as_str())
            && seen_class.resolve() != "Supply"
        {
            return false;
        }
    }
    values_identical(seen, key)
}

/// Parse the `:as(...)` / `:with(...)` adverbs shared by `unique`,
/// `repeated` and `squish` (a false value is the same as leaving it out).
pub(crate) fn distinct_adverbs(args: &[Value]) -> (Option<Value>, Option<Value>) {
    let mut as_func: Option<Value> = None;
    let mut with_func: Option<Value> = None;
    for arg in args {
        if let Some((key, value)) = adverb_pair(arg) {
            // `:$with` passes the variable's container; the adverb is the
            // callable it holds.
            if key == "as" && value.truthy() {
                as_func = Some(value.deref_container());
            } else if key == "with" && value.truthy() {
                with_func = Some(value.deref_container());
            }
        }
    }
    (as_func, with_func)
}

impl Interpreter {
    /// `:with(&[===])` is the default comparison: rakudo takes the plain
    /// (hashed) path for it rather than calling the comparator per pair, so
    /// the core `===` (a built-in `Routine` value) is dropped here. A user
    /// `infix:<===>` (a `Sub`) is a comparator like any other.
    // Cost: O(1).
    pub(crate) fn distinct_comparator(&self, with_fn: Option<Value>) -> Option<Value> {
        let func = with_fn?;
        if let ValueView::Routine { name, .. } = func.view()
            && name == crate::sym!("infix:<===>")
        {
            return None;
        }
        Some(func)
    }
}

/// `DistinctState` methods kept beside their callers: `DistinctState` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait DistinctStateUniqueSquishExt: Sized {
    fn new(mode: DistinctMode, as_fn: Option<Value>, with_fn: Option<Value>) -> Self;
}

impl DistinctStateUniqueSquishExt for DistinctState {
    fn new(mode: DistinctMode, as_fn: Option<Value>, with_fn: Option<Value>) -> Self {
        Self {
            mode,
            as_fn,
            with_fn,
            seen: IdentityIndex::new(),
            with_seen: Vec::new(),
            prev: None,
        }
    }
}

impl Interpreter {
    /// Feed one element through a `unique` / `repeated` / `squish` filter and
    /// answer whether it is emitted. This is the single per-element rule the
    /// eager methods and the lazy pipe stage (`PipeAdaptor::Distinct`, #9159)
    /// share, so the two cannot drift apart.
    ///
    /// Cost: O(1) average (one `:as` call) for keys of a bucketed kind (see `IdentityIndex`)
    /// under `unique`/`repeated`, O(u) key comparisons for other kinds and
    /// O(u) comparator calls under `:with`, u = distinct keys seen so far;
    /// O(1) for `squish`.
    pub(crate) fn distinct_admit(
        &mut self,
        state: &mut DistinctState,
        item: &Value,
    ) -> Result<bool, RuntimeError> {
        // On the first element (nothing seen yet): a core `===` comparator is
        // the default rule (`distinct_comparator`).
        if state.with_fn.is_some() && state.with_seen.is_empty() && state.prev.is_none() {
            state.with_fn = self.distinct_comparator(state.with_fn.take());
        }
        let key = match state.as_fn.clone() {
            // `squish` keeps only the previous needle and rakudo never caches
            // it there (see `cache_seq_needle`).
            Some(func) if state.mode == DistinctMode::Squish => {
                self.call_sub_value(func, vec![item.clone()])?
            }
            Some(func) => cache_seq_needle(self.call_sub_value(func, vec![item.clone()])?),
            None => item.clone(),
        };
        // The default comparison is `===`, i.e. `.WHICH`; resolve a user
        // `WHICH` for the (pure) identity layer (see `runtime::which_identity`).
        if state.with_fn.is_none() {
            self.warm_which_identity_for_identity(&key);
        }
        if state.mode == DistinctMode::Squish {
            let duplicate = match (state.prev.take(), state.with_fn.clone()) {
                (None, _) => false,
                (Some(prev), Some(func)) => self
                    .call_sub_value(func, vec![prev, key.clone()])?
                    .truthy(),
                (Some(prev), None) => values_identical(&prev, &key),
            };
            state.prev = Some(key);
            return Ok(!duplicate);
        }
        let duplicate = if let Some(func) = state.with_fn.clone() {
            // A user comparator defines its own equality class, which the
            // index cannot model, so `:with` keeps the full scan (rakudo's
            // `:with` path is quadratic for the same reason).
            // The seen keys are read in place: cloning the whole list per
            // element made the scan O(u) allocations on top of its calls.
            // A built-in infix operator (`:with(&[==])`) is applied directly,
            // not called as a routine per pair.
            let infix = match func.view() {
                ValueView::Routine { name, .. } => name
                    .as_str()
                    .strip_prefix("infix:<")
                    .and_then(|s| s.strip_suffix('>'))
                    .map(str::to_string),
                _ => None,
            };
            let mut found = false;
            for prev in state.with_seen.iter() {
                let same = match &infix {
                    Some(op) => self.call_infix_routine(op, &[prev.clone(), key.clone()])?,
                    None => self.call_sub_value(func.clone(), vec![prev.clone(), key.clone()])?,
                };
                if same.truthy() {
                    found = true;
                    break;
                }
            }
            found
        } else {
            state.seen.contains_by(&key, dispatch_keys_same)
        };
        if !duplicate {
            if state.with_fn.is_some() {
                state.with_seen.push(key);
            } else {
                state.seen.insert(key);
            }
        }
        Ok(match state.mode {
            DistinctMode::Repeated => duplicate,
            _ => !duplicate,
        })
    }

    /// Cost: O(e) average plus one `:as` call per element, e = elements of the
    /// invocant, plus O(e * j) key comparisons for the j keys of a kind
    /// `IdentityIndex` cannot bucket (a Junction, a by-name Routine, a
    /// Capture, ...). `:with` is O(e * u) comparator calls (u = distinct keys),
    /// as in Rakudo.
    /// A lazy invocant is forced whole. Rakudo: O(e) without `:with` -- see #9161.
    pub(crate) fn dispatch_unique(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (as_func, with_func) = distinct_adverbs(args);

        let items: Vec<Value> = if let Some(list_items) = target.as_list_items() {
            list_items.to_vec()
        } else if let ValueView::LazyList(ll) = target.view() {
            self.force_lazy_list_bridge(&ll)?
        } else if matches!(
            target.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        ) {
            Self::value_to_list(&target)
        } else {
            vec![target]
        };
        let mut state = DistinctState::new(DistinctMode::Unique, as_func, with_func);
        let mut unique_items: Vec<Value> = Vec::new();
        for item in items {
            if self.distinct_admit(&mut state, &item)? {
                unique_items.push(item);
            }
        }

        Ok(Value::seq(unique_items))
    }

    /// Cost: same as `Interpreter::dispatch_unique`: O(e) average, plus
    /// O(e * j) for j keys of an unbucketed kind, O(e * u) comparator calls
    /// under `:with`. Rakudo: O(e) without `:with` -- see #9161.
    pub(crate) fn dispatch_repeated(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (as_func, with_func) = distinct_adverbs(args);

        let items: Vec<Value> = if let Some(list_items) = target.as_list_items() {
            list_items.to_vec()
        } else if let ValueView::LazyList(ll) = target.view() {
            self.force_lazy_list_bridge(&ll)?
        } else if matches!(
            target.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        ) {
            Self::value_to_list(&target)
        } else {
            vec![target]
        };
        let mut state = DistinctState::new(DistinctMode::Repeated, as_func, with_func);
        let mut repeated_items: Vec<Value> = Vec::new();
        for item in items {
            if self.distinct_admit(&mut state, &item)? {
                repeated_items.push(item);
            }
        }

        Ok(Value::seq(repeated_items))
    }

    /// Cost: O(e), e = elements of the invocant (one `===` or one `:with` call per
    /// adjacent pair), plus, with `:as`/`:with`, O(f + A_f) for the env snapshot,
    /// f = free variables of the callbacks, A_f = elements of the Array/Hash
    /// lexicals among them (see `squish_env_snapshot`); O(V), V = env entries,
    /// only when a callback rebinds a lexical.
    pub(crate) fn dispatch_squish(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (as_func, with_func) = distinct_adverbs(args);

        let items: Vec<Value> = if let Some(list_items) = target.as_list_items() {
            list_items.to_vec()
        } else if let ValueView::LazyList(ll) = target.view() {
            self.force_lazy_list_bridge(&ll)?
        } else if matches!(
            target.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        ) {
            Self::value_to_list(&target)
        } else {
            vec![target]
        };
        let source_items = items.clone();

        if items.is_empty() {
            return Ok(Value::seq(Vec::new()));
        }

        // Snapshot the env BY VALUE (container contents detached): the eager
        // pass below runs the user callbacks whose side effects (`@with.push`)
        // now mutate containers IN PLACE through the shared backing node
        // (container identity §3) — a plain `env.clone()` would share those
        // nodes, making the changed-value diff below blind and the revert a
        // no-op, so the lazy iterator's re-run would double the side effects.
        // See `squish_env_snapshot` for which containers are detached.
        let env_before_callbacks = if as_func.is_some() || with_func.is_some() {
            Some(self.squish_env_snapshot(&[as_func.as_ref(), with_func.as_ref()]))
        } else {
            None
        };

        let mut squished_items: Vec<Value> = Vec::new();
        squished_items.push(items[0].clone());

        let mut prev_key = if let Some(func) = as_func.clone() {
            self.call_sub_value(func, vec![items[0].clone()])?
        } else {
            items[0].clone()
        };

        for item in items.iter().skip(1) {
            let key = if let Some(func) = as_func.clone() {
                self.call_sub_value(func, vec![item.clone()])?
            } else {
                item.clone()
            };

            let duplicate = if let Some(func) = with_func.clone() {
                self.call_sub_value(func, vec![prev_key.clone(), key.clone()])?
                    .truthy()
            } else {
                // `===` is `.WHICH`; resolve a user `WHICH` (see `runtime::which_identity`).
                self.warm_which_identity_for_identity(&prev_key);
                self.warm_which_identity_for_identity(&key);
                values_identical(&prev_key, &key)
            };

            if !duplicate {
                squished_items.push(item.clone());
            }
            prev_key = key;
        }

        let result = Value::seq(squished_items);
        if (as_func.is_some() || with_func.is_some())
            && let ValueView::Seq(items) = result.view()
        {
            let mut revert_values = ValueMap::default();
            let mut revert_remove = Vec::new();
            if let Some(before) = env_before_callbacks {
                self.squish_env_diff(before, &mut revert_values, &mut revert_remove);
            }
            let seq_id = items.identity();
            // Entries of Seqs nobody holds any more (never `.iterator`ed) go
            // when the table doubles, so the sweep is amortized O(1).
            let table = &mut self.types.squish_iterator_meta;
            if table.len() >= 16 && table.len().is_power_of_two() {
                table.retain(|_, meta| meta.life.is_alive());
            }
            table.insert(
                seq_id,
                super::super::SquishIteratorMeta {
                    life: items.life(),
                    source_items,
                    as_func,
                    with_func,
                    revert_values,
                    revert_remove,
                },
            );
        }
        Ok(result)
    }
}
