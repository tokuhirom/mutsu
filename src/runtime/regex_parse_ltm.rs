use super::regex_parse::*;
use super::*;
use crate::regex_tree::RegexTree;
use std::hash::{Hash, Hasher};

/// Lower the static subset of the shared source tree directly to the matcher
/// plan.  Prefixes are the execution spelling produced by the existing parser;
/// anything outside this small flag set stays on `parse_regex_structural`,
/// because it may carry sigspace, captures, interpolation, or package state.
pub(super) fn static_execution_policy(pattern: &str) -> Option<(bool, bool, bool, &str)> {
    fn strip_flag<'a>(source: &'a str, flag: &str) -> Option<&'a str> {
        let rest = source.strip_prefix(flag)?;
        if rest.is_empty()
            || rest.starts_with(char::is_whitespace)
            || rest.starts_with(':')
            || rest.starts_with('/')
        {
            Some(rest.trim_start())
        } else {
            None
        }
    }

    let mut source = pattern.trim_start();
    let mut ratchet = false;
    let mut ignore_case = false;
    let mut ignore_mark = false;
    loop {
        if let Some(rest) = strip_flag(source, ":ratchet") {
            ratchet = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":i") {
            ignore_case = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":ignorecase") {
            ignore_case = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":m") {
            ignore_mark = true;
            source = rest;
        } else if let Some(rest) = strip_flag(source, ":ignoremark") {
            ignore_mark = true;
            source = rest;
        } else if source.starts_with(":s") || source.starts_with(":sigspace") {
            // `WithWhitespace` is a source/model wrapper, but sigspace changes
            // matching and requires the runtime's WsRule policy.
            return None;
        } else {
            break;
        }
    }

    Some((ratchet, ignore_case, ignore_mark, source))
}

fn lower_static_execution_pattern(pattern: &str) -> Option<RegexPattern> {
    // A proto-token candidate's `<sym>` expansion carries a marked capture
    // name the tree lowerer does not know; the established parser reads it.
    if pattern.contains(super::regex_parse_core::SYM_LITERAL_CAPTURE_MARK) {
        return None;
    }
    let (ratchet, ignore_case, ignore_mark, source) = static_execution_policy(pattern)?;
    // `lower_execution` declines every bare `<name>` / `<.name>` subrule, so
    // building the tree for such a pattern is work thrown away before the
    // established parser runs anyway. Nearly every grammar rule body is one,
    // and the tree parse runs each subrule's argument text through the full
    // expression parser (#17640).
    if super::regex_bare_subrule_scan::has_bare_subrule_call(source) {
        return None;
    }
    let tree = RegexTree::parse_static(source, false)?;
    tree.lower_execution(ratchet, ignore_case, ignore_mark)
}

/// Lower a parser-produced tree using the execution policy already encoded in
/// the regex value. The value's string remains the compatibility spelling, but
/// the body is no longer reparsed when the tree can provide the static plan.
fn lower_static_execution_tree(pattern: &str, tree: &RegexTree) -> Option<RegexPattern> {
    let (ratchet, ignore_case, ignore_mark, _) = static_execution_policy(pattern)?;
    // The direct VarInterp plan reads the match environment, while the
    // established parser resolves an outer lexical at each regex evaluation.
    // Keep the combination on that path until the tree carries lexical-cell
    // identity; otherwise a pattern such as `m/^ $value $/` can retain the
    // first loop iteration's value.
    if tree.contains_anchor() && !tree.interpolation_names().is_empty() {
        return None;
    }
    tree.lower_execution(ratchet, ignore_case, ignore_mark)
}

/// If the iterator is positioned right after a `<` that opens a code
/// assertion (`<?{ ... }>`, `<!{ ... }>`) or closure interpolation
/// (`<{ ... }>`), consume the whole thing verbatim into `current` and
/// return `true`. Otherwise leave the iterator untouched and return `false`.
///
/// The body is arbitrary Raku code and may contain unbalanced `<`/`>` (e.g.
/// `<=`, `>=`), which would desynchronize a naive angle-bracket depth
/// counter and hide a top-level `|` that follows the assertion — see
/// `split_top_level_alternation`. Mirrors the real `CodeAssertion` scanner
/// in `regex_parse_core.rs`, which tracks braces only, not angle brackets.
pub(super) fn consume_code_assertion_verbatim(
    open_ch: char,
    chars: &mut std::iter::Peekable<std::str::Chars>,
    current: &mut String,
) -> bool {
    let mut lookahead = chars.clone();
    let marker = lookahead.next();
    let opens_code = matches!(marker, Some('?') | Some('!')) && lookahead.peek() == Some(&'{')
        || marker == Some('{');
    if !opens_code {
        return false;
    }
    current.push(open_ch); // '<'
    if marker != Some('{') {
        current.push(chars.next().unwrap()); // '?' or '!'
    }
    current.push(chars.next().unwrap()); // '{'
    let mut brace_depth = 1usize;
    for ch in chars.by_ref() {
        current.push(ch);
        if ch == '{' {
            brace_depth += 1;
        } else if ch == '}' {
            brace_depth -= 1;
            if brace_depth == 0 {
                break;
            }
        }
    }
    if chars.peek() == Some(&'>') {
        current.push(chars.next().unwrap());
    }
    true
}

impl Interpreter {
    /// Parse a runtime (`Match`-mode) regex pattern, returning a shared
    /// `Arc<RegexPattern>`. For a static pattern the compiled tree is memoized
    /// in `REGEX_PARSE_CACHE`, so a repeat call (the hot match loop re-fetches
    /// the same pattern on every step / iteration) is a refcount bump rather
    /// than a deep clone of the whole token tree (the previous owned-`RegexPattern`
    /// cache cloned the tree on every hit — analysis-2026-09 §8.4).
    pub(super) fn parse_regex(&self, pattern: &str) -> Option<std::sync::Arc<RegexPattern>> {
        // A regex parsed (and cached) on its own, even when a `<$var>` splice
        // asks for it in the middle of another pattern's parse.
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // A qq atom's fallback parse is not cached (see
        // `in_regex_qq_fallback_parse`).
        if super::regex_qq_array_interp::in_regex_qq_fallback_parse() {
            return self
                .parse_regex_uncached(pattern, RegexParseMode::Match)
                .map(std::sync::Arc::new);
        }
        let package = self.current_package_sym();
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        if regex_pattern_is_static(pattern) {
            // Parsing resolves grammar tokens against the current package (and
            // may fold their bodies in), so the cache key includes the package;
            // a stale token-registry generation forces a re-parse.
            let cache_key = (package, None);
            let cached = REGEX_PARSE_CACHE.with(|c| {
                c.borrow()
                    .get(&cache_key)
                    .and_then(|bucket| bucket.get(pattern))
                    .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                    .map(|(_, p)| std::sync::Arc::clone(p))
            });
            if let Some(cached) = cached {
                crate::vm::vm_stats::record_regex_parse_cache(true);
                let inputs = cached.derived.plan_inputs.get().map(|p| &**p);
                crate::regex_syntax::plan_inputs::merge(inputs);
                if let Some(inputs) = inputs {
                    self.verify_plan_inputs_hold(pattern, inputs);
                }
                return Some(cached);
            }
            crate::vm::vm_stats::record_regex_parse_cache(false);
            let stored = self.stored_rule_plan(pattern);
            if let Some(stored) = &stored {
                self.verify_stored_rule_plan(pattern, stored);
            }
            let parsed = match stored.or_else(|| lower_static_execution_pattern(pattern)) {
                // The tree path lowers only text it can lower without asking
                // the registry anything: it declines every `<name>`. (A stored
                // plan already carries its own inputs; this set is a no-op.)
                Some(lowered) => {
                    let _ = lowered.derived.plan_inputs.set(std::sync::Arc::default());
                    Some(lowered)
                }
                None => self.parse_regex_uncached(pattern, RegexParseMode::Match),
            }
            .map(std::sync::Arc::new);
            if let Some(ref p) = parsed {
                crate::vm::vm_stats::record_regex_plan_inputs(
                    p.derived.plan_inputs.get().is_some_and(|i| !i.uncacheable),
                );
                REGEX_PARSE_CACHE.with(|c| {
                    c.borrow_mut()
                        .entry(cache_key)
                        .or_default()
                        .insert(pattern.to_owned(), (tok_gen, std::sync::Arc::clone(p)));
                });
            }
            return parsed;
        }

        // Interpolation is the unavoidable allocation for a dynamic pattern;
        // retain that concrete text as the cache key so an unchanged runtime
        // value parses only once. The structural parse can still consult
        // ambient state (for example `<$var>` or `<~~>`), so such entries are
        // kept out of this cache by the flag maintained by the parser.
        // Every plain scalar the pattern names is read where the cursor
        // reaches it (ADR-12917 direction 2, #14510), whichever entry point
        // parses it.
        let pattern = &*self.with_match_time_scalars(pattern, Vec::new());
        // A pattern whose pre-pass reads nothing parses the same way every
        // time (`REGEX_PURE_DYNAMIC_PARSE_CACHE`).
        let pure_cached = crate::runtime::regex_parse::REGEX_PURE_DYNAMIC_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&package)
                .and_then(|bucket| bucket.get(pattern))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = pure_cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(cached);
        }
        use super::regex_value_keyed_parse::KeyedBy;
        // Its parse read only `<$var>` values, and they are still bound.
        if let Some((cached, _)) =
            self.value_keyed_parse_lookup(KeyedBy::Source, package, pattern, tok_gen, false)
        {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(cached);
        }
        let (interpolated, consulted) = match self.interpolate_regex_scalars_traced(pattern) {
            Ok(s) => s,
            Err(e) => {
                crate::runtime::regex_parse::PENDING_REGEX_ERROR.with(|err| {
                    *err.borrow_mut() = Some(e);
                });
                return None;
            }
        };
        let cached = crate::runtime::regex_parse::REGEX_INTERPOLATED_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&package)
                .and_then(|bucket| bucket.get(interpolated.as_str()))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            // That cache holds only parses that read no ambient state, so a
            // text whose pre-pass read nothing may skip the pre-pass next time.
            if !consulted {
                Self::pure_dynamic_parse_store(package, pattern, tok_gen, &cached);
            }
            return Some(cached);
        }
        // A pattern that splices a Regex value (`<$rx>`) is stored keyed by the
        // value's identity as well (`regex_value_keyed_parse`).
        if let Some((cached, reads)) = self.value_keyed_parse_lookup(
            KeyedBy::Interpolated,
            package,
            &interpolated,
            tok_gen,
            !consulted,
        ) {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            if let Some(reads) = reads {
                let source = pattern.to_owned();
                Self::value_keyed_store_reads(KeyedBy::Source, package, source, tok_gen, &reads, &cached);
            }
            return Some(cached);
        }
        crate::vm::vm_stats::record_regex_parse_cache(false);

        // The ambient-read flag belongs to one top-level parse. Clear a flag
        // left by a previous parse before entering the recursive parser, then
        // consume this parse's result so an impure pattern does not disable
        // caching for all later independent patterns.
        crate::runtime::regex_parse::PARSE_CONSULTED_AMBIENT_STATE.with(|flag| flag.set(false));
        let enclosing = super::regex_value_keyed_parse::begin_window();
        let parsed = self
            .parse_regex_uncached_interpolated(&interpolated, RegexParseMode::Match)
            .map(std::sync::Arc::new);
        let reads = super::regex_value_keyed_parse::end_window(enclosing);
        let ambient_read = crate::runtime::regex_parse::PARSE_CONSULTED_AMBIENT_STATE
            .with(|flag| flag.replace(false));
        if ambient_read {
            if let Some(ref p) = parsed {
                if !consulted {
                    let source = pattern.to_owned();
                    Self::value_keyed_parse_store(KeyedBy::Source, package, source, tok_gen, &reads, p);
                }
                Self::value_keyed_parse_store(KeyedBy::Interpolated, package, interpolated, tok_gen, &reads, p);
            }
        } else if !consulted && let Some(ref p) = parsed {
            Self::pure_dynamic_parse_store(package, pattern, tok_gen, p);
        } else if let Some(ref p) = parsed {
            crate::runtime::regex_parse::REGEX_INTERPOLATED_PARSE_CACHE.with(|c| {
                let mut cache = c.borrow_mut();
                let bucket = cache.entry(package).or_default();
                if bucket.len() >= crate::runtime::regex_parse::INTERPOLATED_PARSE_CACHE_MAX {
                    bucket.clear();
                }
                bucket.insert(interpolated, (tok_gen, std::sync::Arc::clone(p)));
            });
        }
        parsed
    }

    /// Record the parse of a dynamic `pattern` whose interpolation pre-pass
    /// read nothing (`REGEX_PURE_DYNAMIC_PARSE_CACHE`).
    // Cost: O(n), n = the pattern's length (one hash and one copy).
    fn pure_dynamic_parse_store(
        package: crate::symbol::Symbol,
        pattern: &str,
        tok_gen: u64,
        parsed: &std::sync::Arc<RegexPattern>,
    ) {
        crate::runtime::regex_parse::REGEX_PURE_DYNAMIC_PARSE_CACHE.with(|c| {
            let mut cache = c.borrow_mut();
            let bucket = cache.entry(package).or_default();
            if bucket.len() >= crate::runtime::regex_parse::INTERPOLATED_PARSE_CACHE_MAX {
                bucket.clear();
            }
            bucket.insert(pattern.to_owned(), (tok_gen, std::sync::Arc::clone(parsed)));
        });
    }

    /// Parse a regex value while retaining parser-produced source provenance.
    /// Values with a supported source tree use it directly, including the
    /// match-time angle value interpolation node. Values synthesized by
    /// runtime code, and trees outside the current execution subset, retain
    /// the established string parser path.
    pub(super) fn parse_regex_value(&self, value: &Value) -> Option<std::sync::Arc<RegexPattern>> {
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // A refcount bump: this runs on every match attempt.
        let pattern: std::sync::Arc<String> = match value.view() {
            ValueView::Regex(pattern) => std::sync::Arc::clone(&pattern),
            ValueView::RegexWithAdverbs(adverbs) => std::sync::Arc::clone(&adverbs.pattern),
            _ => return None,
        };
        let Some(tree) = value.regex_source_tree() else {
            return self.parse_regex_for_match(&pattern);
        };
        // What this tree says about itself is decided once per tree
        // (`regex_value_memo`), not on every match.
        let facts = super::regex::regex_value_memo::regex_value_facts(value, tree, &pattern);
        self.parse_regex_value_with_facts(&pattern, tree, &facts)
    }

    /// [`Self::parse_regex_value`] for a caller that already holds the value's
    /// pattern text, source tree and `regex_value_facts`: the facts lookup
    /// (a thread-local probe and a compare of the pattern text) is then not
    /// paid a second time on the same match attempt.
    pub(super) fn parse_regex_value_with_facts(
        &self,
        pattern: &std::sync::Arc<String>,
        tree: &crate::regex_tree::RegexTree,
        facts: &super::regex::regex_value_memo::RegexValueFacts,
    ) -> Option<std::sync::Arc<RegexPattern>> {
        let _independent = super::regex_parse_numbering::IndependentParseScope::enter();
        // Array interpolation is retained in the source tree for RakuAST,
        // but the established parser resolves its elements at match time.
        // Do not cache the resulting execution plan under either the
        // source-tree fingerprint or the ordinary pattern key, neither of
        // which has an array-content component. This is especially important
        // for `<?before @values>`: the array is nested inside a lookaround, so
        // the outer pattern can otherwise look static to the top-level cache
        // even though its inner plan was built from the old array value.
        if facts.contains_array_interpolation {
            return self
                .parse_regex_uncached(pattern, RegexParseMode::Match)
                .map(std::sync::Arc::new);
        }
        // Angle value interpolation is source-representable, but its lexical
        // value is read and reparsed while the runtime builds the nested
        // regex. Do not cache that plan by source tree alone: the lexical may
        // be reassigned to a different aggregate, string, Regex, or other
        // value before the next match.
        // `parse_regex` keys such a plan by the values it read
        // (`regex_value_keyed_parse`), so a rebound lexical re-parses.
        if facts.contains_regex_value_interpolation {
            return self.parse_regex_for_match(pattern);
        }
        let interpolation_names = &facts.interpolation_names;
        // The direct tree plan's VarInterp atom intentionally handles the
        // plain scalar case. Regex values, collections, and other objects
        // retain the established parser path because their interpolation has
        // type-specific semantics (a Regex is recompiled, a Hash is
        // rejected, and a Junction becomes alternatives). Do this before the
        // tree-plan cache lookup because the lexical may change type between
        // matches.
        // Case-folding and ignore-mark also stay on the parser path: their
        // value-aware Unicode expansion needs the interpolated text to join
        // the pattern's fold/remapping pass.
        if (!interpolation_names.is_empty() && facts.folds)
            || interpolation_names.iter().any(|name| {
                self.env
                    .get(name)
                    .or_else(|| self.env.get(&format!("${name}")))
                    .is_some_and(|value| {
                        !matches!(
                            value.deref_container().view(),
                            ValueView::Int(_)
                                | ValueView::BigInt(_)
                                | ValueView::Num(_)
                                | ValueView::Str(_)
                                | ValueView::Bool(_)
                                | ValueView::Rat(_, _)
                                | ValueView::FatRat(_, _)
                                | ValueView::BigRat(_, _)
                                | ValueView::Complex(_, _)
                                | ValueView::Nil
                        )
                    })
            })
        {
            return self.parse_regex_for_match(pattern);
        }
        let pkg = self.current_package_sym();
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        // The plan this tree was lowered to for this package and token
        // generation: the same answer the plan cache below gives, without
        // hashing the tree and the pattern to find it.
        if let Some(plan) = facts.plan_for(pkg, tok_gen) {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            return Some(plan);
        }
        // Include the tree fingerprint in the existing plan-cache key. This
        // keeps the cache honest if a future parser creates two source trees
        // with the same compatibility spelling.
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        tree.hash(&mut hasher);
        let cache_key = (pkg, Some(hasher.finish()));
        let cached = REGEX_PARSE_CACHE.with(|c| {
            c.borrow()
                .get(&cache_key)
                .and_then(|bucket| bucket.get(pattern.as_str()))
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, p)| std::sync::Arc::clone(p))
        });
        if let Some(cached) = cached {
            crate::vm::vm_stats::record_regex_parse_cache(true);
            facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(&cached));
            return Some(cached);
        }
        crate::vm::vm_stats::record_regex_parse_cache(false);

        // Only a direct tree plan may be cached under the tree fingerprint:
        // its VarInterp atoms read the lexical at match time. The parser
        // fallback interpolates the current value into the plan, so it goes
        // through `parse_regex`, whose caches key by the interpolated text.
        let Some(parsed) = lower_static_execution_tree(pattern, tree).map(std::sync::Arc::new)
        else {
            let parsed = self.parse_regex_for_match(pattern);
            if facts.parse_plan_is_static
                && let Some(plan) = &parsed
            {
                facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(plan));
            }
            return parsed;
        };
        REGEX_PARSE_CACHE.with(|c| {
            c.borrow_mut()
                .entry(cache_key)
                .or_default()
                .insert(pattern.to_string(), (tok_gen, std::sync::Arc::clone(&parsed)));
        });
        facts.store_plan(pkg, tok_gen, std::sync::Arc::clone(&parsed));
        Some(parsed)
    }
}

#[cfg(test)]
mod static_execution_tests {
    use super::*;

    #[test]
    fn lowers_literal_sequence_without_runtime_reparse() {
        let pattern = lower_static_execution_pattern("test").expect("static pattern");
        assert_eq!(pattern.tokens.len(), 4);
        assert!(
            pattern
                .tokens
                .iter()
                .all(|token| matches!(token.atom, RegexAtom::Literal(_)))
        );
    }

    #[test]
    fn lowers_flags_and_quantifiers() {
        let pattern = lower_static_execution_pattern(":ratchet :i \\d+").expect("static pattern");
        assert!(pattern.ignore_case);
        assert!(matches!(
            pattern.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::CharClass(_),
                quant: RegexQuant::OneOrMore,
                ratchet: true,
                ..
            }]
        ));
    }

    #[test]
    fn leaves_sigspace_and_unsupported_syntax_on_the_parser_path() {
        assert!(lower_static_execution_pattern(":s a b").is_none());
        assert!(lower_static_execution_pattern("a.b").is_some());
        assert!(lower_static_execution_pattern("\\c[SPACE]").is_none());
        assert!(lower_static_execution_pattern("[ab]+ %% ','").is_none());
        let capture = lower_static_execution_pattern("(a)").expect("capture group");
        assert!(matches!(
            capture.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::CaptureGroup(_),
                quant: RegexQuant::One,
                ..
            }]
        ));
        // A quoted escape decodes to the character it denotes.
        let space = lower_static_execution_pattern(r#""\x20""#).expect("decoded quote");
        assert!(matches!(
            space.tokens.as_slice(),
            [RegexToken {
                atom: RegexAtom::Literal(' '),
                ..
            }]
        ));
        assert!(lower_static_execution_pattern("\u{1}42\u{1}").is_none());
    }

    #[test]
    fn preserves_start_anchor_through_whitespace_wrapper() {
        let tree = RegexTree::parse_static("^ '/'+ ", false).expect("source tree");
        let pattern = tree
            .lower_execution(false, false, false)
            .expect("execution plan");
        assert!(pattern.anchor_start);
    }

    #[test]
    fn lowers_from_parser_tree_without_using_value_spelling() {
        let tree = RegexTree::parse_static("tree", false).expect("source tree");
        let value = Value::regex("stale".to_string()).with_regex_source_tree(tree);
        let interp = Interpreter::new();
        let parsed = interp.parse_regex_value(&value).expect("execution plan");
        let literals: String = parsed
            .tokens
            .iter()
            .filter_map(|token| match token.atom {
                RegexAtom::Literal(ch) => Some(ch),
                _ => None,
            })
            .collect();
        assert_eq!(literals, "tree");
    }

    #[test]
    fn lowers_rule_declaration_whitespace_from_source_tree() {
        let mut tree = RegexTree::parse_static("a b", true).expect("source tree");
        tree.declaration_kind = Some(crate::regex_tree::RegexDeclKind::Rule);
        let pattern = tree
            .lower_execution(false, false, false)
            .expect("execution plan");
        assert!(matches!(
            pattern.tokens.as_slice(),
            [
                RegexToken {
                    atom: RegexAtom::Literal('a'),
                    ..
                },
                RegexToken {
                    atom: RegexAtom::WsRule,
                    ..
                },
                RegexToken {
                    atom: RegexAtom::Literal('b'),
                    ..
                }
            ]
        ));
    }
}
