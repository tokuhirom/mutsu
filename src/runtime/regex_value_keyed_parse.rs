//! The runtime side of the value-keyed regex parse memo (#10716): looking up
//! and storing a parse by the identity of the values it read. The reads
//! window, the types and the caches are in `regex_syntax::value_keyed`.

use super::*;
pub(crate) use crate::regex_syntax::value_keyed::*;
use crate::symbol::Symbol;
use std::sync::Arc;

impl Interpreter {
    /// The value `<$var_name>` interpolates: the `${name}` fallback and the
    /// deref mirror the bare-`$name` interpolation path (a defining-scope
    /// capture may have boxed the scalar into a shared cell).
    ///
    /// Read through `get_env_with_main_alias`, the by-name chokepoint a
    /// plain `$name` read also reaches: a file-scope lexical of the running
    /// routine's own compunit (a module's `our $RE`) is not in `env` when the
    /// routine is called from a scope that did not import it directly. Like
    /// the bare-`$name` path, a `<$re>` re-resolving `$re`'s own pattern text
    /// sees `$re`'s defining scope first (`REGEX_INTERP_CLOSURE_SCOPE`):
    /// `rx/$base$p/` built in a routine still finds its `$base` when spliced
    /// into another regex.
    // Cost: O(1) expected, three by-name probes.
    pub(super) fn regex_value_var(&self, var_name: &str) -> Option<Value> {
        super::regex::regex_helpers::interp_closure_scope_get(var_name)
            .or_else(|| self.get_env_with_main_alias(var_name))
            .or_else(|| self.get_env_with_main_alias(&format!("${var_name}")))
            // A module routine's own file-scope `our $re` is not in the env of a
            // call made from a `gather` body (the body runs over a snapshot of
            // its creator's env, not the loader's): the routine still sees it
            // lexically, so ask the `our` store last, and only from inside a
            // routine declared in a file (never for a script's own undeclared name).
            .or_else(|| {
                self.routine_stack()
                    .iter()
                    .rev()
                    .find(|f| !f.is_block)
                    .and_then(|f| f.def_file)?;
                self.get_our_var(var_name)
            })
            .map(Value::into_deref)
    }

    /// The tree stored for `text` in `package`, if the variables it read are
    /// still bound to the same values, with those reads when `want_reads`. A
    /// hit inside an enclosing window records the reads there.
    // Cost: O(r) expected, r = the entry's reads (an env lookup each).
    pub(super) fn value_keyed_parse_lookup(
        &self,
        by: KeyedBy,
        package: Symbol,
        text: &str,
        tok_gen: u64,
        want_reads: bool,
    ) -> Option<KeyedHit> {
        by.cache().with(|c| {
            let cache = c.borrow();
            let entry = cache.get(&package)?.get(text)?;
            if entry.tok_gen != tok_gen
                || !entry.reads.iter().all(|read| {
                    self.regex_value_var(&read.name)
                        .is_some_and(|now| now.same_binding(&read.value))
                })
            {
                return None;
            }
            PARSE_READS.with(|r| {
                if let Some(window) = r.borrow_mut().as_mut() {
                    window.reads.extend(entry.reads.iter().cloned());
                }
            });
            Some((
                Arc::clone(&entry.pattern),
                want_reads.then(|| entry.reads.clone()),
            ))
        })
    }

    /// Store a parse whose window recorded only keyed reads.
    // Cost: O(1) amortized.
    pub(super) fn value_keyed_parse_store(
        by: KeyedBy,
        package: Symbol,
        text: String,
        tok_gen: u64,
        reads: &ParseReads,
        pattern: &Arc<RegexPattern>,
    ) {
        if reads.unkeyed || reads.reads.is_empty() {
            return;
        }
        Self::value_keyed_store_reads(by, package, text, tok_gen, &reads.reads, pattern);
    }

    /// Store `pattern` under `text`, valid while `reads` still hold.
    // Cost: O(r) amortized, r = the reads (one clone each).
    pub(super) fn value_keyed_store_reads(
        by: KeyedBy,
        package: Symbol,
        text: String,
        tok_gen: u64,
        reads: &[ValueRead],
        pattern: &Arc<RegexPattern>,
    ) {
        by.cache().with(|c| {
            let mut cache = c.borrow_mut();
            let bucket = cache.entry(package).or_default();
            if bucket.len() >= VALUE_KEYED_PARSE_CACHE_MAX {
                bucket.clear();
            }
            bucket.insert(
                text,
                KeyedEntry {
                    tok_gen,
                    reads: reads.into(),
                    pattern: Arc::clone(pattern),
                },
            );
        });
    }
}
