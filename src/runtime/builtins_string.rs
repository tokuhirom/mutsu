use super::*;
use crate::builtins::split::{SplitOpts, SplitSink};
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    // chr / ord / chrs / ords / unival / univals removed (Slice 6.3 / Category A
    // dedup): native implementations in src/builtins/functions.rs are
    // authoritative (reached via call_function_fallback -> native_function).
    // chrs is routed through native_function_variadic; ords/unival/univals are in
    // native_function_1arg (unival/univals delegate to the .unival/.univals
    // method, the single source of truth in the `Cool.unival`/`univals` rows).
    // flip / lc / uc / tc / trim / chars removed (Slice 6.3 dedup) — same.

    /// Handle .split() method with full support for regex splitters, limits, and named params.
    pub(crate) fn handle_split_method(
        &mut self,
        target: Value,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use crate::builtins::split::parse_split_limit;

        self.read_split_adverbs(&mut args)?;
        let (positional, mut opts) = SplitOpts::from_args(&args);
        if positional.is_empty() {
            return Err(RuntimeError::new("Must specify a pattern for split"));
        }

        opts.check_conflicts("Str")?;

        let splitter = positional[0].clone();
        if positional.len() > 1 {
            opts.limited = true;
            opts.limit = parse_split_limit(positional[1])?;
        }

        let base = crate::value::str_iter::shared_text(&target);
        if let Some(uncut) = Self::uncut_text(&splitter, &opts, &base) {
            return Ok(uncut);
        }
        let mut sink = SplitSink::new(&opts, &base);
        let split = self.with_regex_closure_scope(Some(splitter.clone()), |me| {
            me.split_with_splitter(&base, &splitter, &opts, &mut sink)
        });
        crate::runtime::runtime_init::surface_regex_error(split)?;
        Ok(Value::seq_bare_values(sink.finish()))
    }

    /// Handle split() function with full support for regex splitters.
    pub(crate) fn handle_split_function(
        &mut self,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use crate::builtins::split::parse_split_limit;

        self.read_split_adverbs(&mut args)?;
        let (positional, mut opts) = SplitOpts::from_args(&args);
        if positional.len() < 2 {
            return Err(RuntimeError::new(
                "split requires at least 2 arguments: splitter and string",
            ));
        }

        let target = positional[1].clone();
        // A wrapped regex: the method's call, below the wrappers.
        let mut call = vec![positional[0].clone()];
        call.extend(positional[2..].iter().map(|arg| (*arg).clone()));
        call.extend(args.iter().filter(|arg| matches!(arg.view(), ValueView::Pair(..))).cloned());
        if let Some(done) = self.method_through_regex_wrappers(&target, "split", &call, 0) {
            return done;
        }
        let splitter = self.splitter_elements(positional[0])?;
        let splitter = self.splitter_regexes(&splitter);
        if positional.len() > 2 {
            opts.limited = true;
            opts.limit = parse_split_limit(positional[2])?;
        }

        let base = crate::value::str_iter::shared_text(&target);
        if let Some(uncut) = Self::uncut_text(&splitter, &opts, &base) {
            return Ok(uncut);
        }
        let mut sink = SplitSink::new(&opts, &base);
        crate::runtime::runtime_init::surface_regex_error(self.split_with_splitter(&base, &splitter, &opts, &mut sink))?;
        Ok(Value::seq_bare_values(sink.finish()))
    }

    /// Replaces each adverb that holds an object or a type with what its `Bool`
    /// answers, which `:v`, `:k`, `:kv` and `:p` read as a number: `"0"` is False,
    /// `Nil` is False with a warning and any other text throws.
    // Cost: O(a), a = arguments, plus the `Bool` calls.
    fn read_split_adverbs(&mut self, args: &mut [Value]) -> Result<(), RuntimeError> {
        for arg in args {
            let read = match arg.view() {
                ValueView::Pair(key, value)
                    if matches!(key.as_str(), "v" | "k" | "kv" | "p" | "skip-empty")
                        && matches!(
                            value.view(),
                            ValueView::Instance { .. } | ValueView::Package(_)
                        ) =>
                {
                    Some((key.clone(), value.clone()))
                }
                _ => None,
            };
            let Some((key, value)) = read else {
                continue;
            };
            let answer = self.call_method_with_values(value, "Bool", Vec::new())?;
            let on = if key == "skip-empty" {
                answer
            } else {
                let number = self.call_method_with_values(answer, "Numeric", Vec::new())?;
                Self::unhandled_failure_error(&number)?;
                number
            };
            *arg = Value::pair(key, Value::truth(on.truthy()));
        }
        Ok(())
    }

    /// [`SplitOpts::uncut`] for a `splitter` that is a single string.
    // Cost: O(1).
    fn uncut_text(splitter: &Value, opts: &SplitOpts, base: &std::sync::Arc<crate::value::StrBody>) -> Option<Value> {
        let single = !Self::is_regex_like_value(splitter) && !matches!(splitter.view(), ValueView::Array(..));
        single.then(|| opts.uncut(splitter, base)).flatten()
    }

    /// Core split implementation that handles string, regex, and list
    /// splitters, delivering every piece to `sink`.
    fn split_with_splitter(
        &mut self,
        text: &str,
        splitter: &Value,
        opts: &SplitOpts,
        sink: &mut SplitSink<'_>,
    ) -> Result<(), RuntimeError> {
        let limit = opts.limit;
        let want_matches = opts.reports_matches();
        let parts = match splitter.view() {
            ValueView::Regex(pattern) => {
                return self.split_by_regex(text, &pattern, limit, want_matches, sink);
            }
            ValueView::RegexWithAdverbs(a) => {
                return self.split_by_regex(text, &a.pattern, limit, want_matches, sink);
            }
            ValueView::Array(items, _) => {
                // Check if any item is a regex
                let has_regex = items.iter().any(|v| {
                    matches!(
                        v.view(),
                        ValueView::Regex(_) | ValueView::RegexWithAdverbs(..)
                    )
                });
                if has_regex {
                    self.split_by_regex_list(text, &items, limit, want_matches)?
                } else {
                    let strings: Vec<Value> = items.iter().map(crate::builtins::split::splitter_text).collect();
                    crate::builtins::split::split_by_strings(text, &strings, limit, sink);
                    return Ok(());
                }
            }
            _ => {
                let sep = splitter.to_string_value();
                // The one string splitter the pure cascade uses too: it
                // matches only at grapheme boundaries.
                crate::builtins::split::split_by_string(text, &sep, limit)
            }
        };
        sink.extend(parts);
        Ok(())
    }

    /// Build the `Match` object a `:v`/`:kv`/`:p` split reports for one regex
    /// separator. It is the same construction `~~ /…/` and `.match` use, so a
    /// separator Match carries the engine's span-bearing positional AND named
    /// captures (`$<name>` on a split separator used to come back `Nil`) and
    /// their `.from`/`.to` are real offsets into the split subject.
    fn split_separator_match(&mut self, mut caps: RegexCaptures, text: &str) -> Value {
        let from = caps.from as i64;
        let to = caps.to as i64;
        let mtarget = caps.target_or_new(text);
        self.reduce_regex_captures_made(&mut caps, Some(&mtarget));
        Value::make_match_object_full_visible(from, to, &caps.positional, &caps.named, mtarget)
            .with_match_cursor_pos(caps.narrowed_pos())
    }

    /// Split by a single regex pattern. `want_matches` says whether the caller
    /// reports the separators as `Match` objects (`:v`/`:kv`/`:p`); a plain
    /// split never shows them, so none is built.
    // Cost: O(n + k) plus the engine's per-match cost, n = chars of the invocant,
    // k = pieces; one shared MatchTarget, each separator Match shares it (O(1)),
    // and each piece is a slice of the invocant or a short inline copy. Each
    // piece goes to `sink` as it is found, with no intermediate piece list.
    fn split_by_regex(
        &mut self,
        text: &str,
        pattern: &str,
        limit: Option<usize>,
        want_matches: bool,
        sink: &mut SplitSink<'_>,
    ) -> Result<(), RuntimeError> {
        if limit == Some(0) {
            return Ok(());
        }
        // One target for the whole walk. Each `MatchTarget` copies the subject
        // and its char vector, so building one per separator made a regex split
        // O(separators x subject) -- 11.9 s on 80 KB against rakudo's 0.26 s
        // (#8247).
        let target = MatchTarget::new(text);
        let n_chars = target.chars().len();
        // The engine reports char positions; pieces are byte ranges of `text`.
        let mut bytes = crate::runtime::char_byte_cursor::CharByteCursor::new(text);
        // A static pattern is parsed once for the whole walk.
        let parsed = self.regex_walk_pattern(pattern);

        let max_splits = limit.map(|l| if l > 0 { l - 1 } else { 0 });
        let mut splits_done = 0;
        let mut pos = 0; // current segment start
        let mut search_from = 0; // where to start searching for next match

        // No separator `Match` to build: the spans alone decide the pieces, so
        // the whole walk is one engine entry, as `.comb` does it (#19685).
        // The spans are the ones the loop below would find, separator by
        // separator; a pattern that answers differently is declined there.
        if !want_matches
            && max_splits != Some(0)
            && let Some(parsed) = &parsed
            && self.regex_spans_from_target(parsed, &target, |from, to| {
                sink.push(
                    Piece::Range(bytes.byte_of(pos), bytes.byte_of(from)),
                    Some(SplitMatch {
                        from,
                        to,
                        matched: Value::NIL,
                        splitter_index: 0,
                        is_regex: true,
                        match_obj: None,
                    }),
                );
                splits_done += 1;
                pos = if from == to { from } else { to };
                max_splits.is_none_or(|max| splits_done < max)
            })
        {
            if pos <= n_chars {
                sink.push(Piece::Range(bytes.byte_of(pos), text.len()), None);
            }
            return Ok(());
        }

        loop {
            if let Some(max) = max_splits
                && splits_done >= max
            {
                break;
            }
            if search_from > n_chars {
                break;
            }
            // Try to match regex starting from search_from, using full text for context
            let found = match &parsed {
                Some(parsed) => self
                    .regex_match_parsed_from_target(parsed, &target, search_from)
                    .map(|mut caps| {
                        if want_matches {
                            caps.set_target(Some(target.clone()));
                        }
                        caps
                    }),
                None => self.regex_match_with_captures_from_target(pattern, &target, search_from),
            };
            let Some(caps) = found else {
                break;
            };
            let (from, to) = (caps.from, caps.to);
            search_from = caps.resume_pos();
            let segment = Piece::Range(bytes.byte_of(pos), bytes.byte_of(from));
            let match_obj = want_matches.then(|| self.split_separator_match(caps, text));
            sink.push(
                segment,
                Some(SplitMatch {
                    from,
                    to,
                    // The separator Match is what `:v` reports; no copy of
                    // its text is needed (#19201).
                    matched: Value::NIL,
                    splitter_index: 0,
                    is_regex: true,
                    match_obj,
                }),
            );
            splits_done += 1;
            pos = to;
        }

        if pos <= n_chars {
            sink.push(Piece::Range(bytes.byte_of(pos), text.len()), None);
        }
        Ok(())
    }

    /// Split by a list of splitters (mix of string and regex).
    ///
    /// Each splitter's next match is cached and re-searched only once the
    /// cursor has moved past its start, so a rare or absent splitter is not
    /// rescanned to the end once per piece (#9145).
    // Cost: O(s*n + k) searches, n = chars of the invocant, s = splitters,
    // k = pieces: each splitter's searches start at strictly increasing
    // cursors beyond its previous match, a k-way merge of the find streams.
    fn split_by_regex_list(
        &mut self,
        text: &str,
        splitters: &[Value],
        limit: Option<usize>,
        want_matches: bool,
    ) -> Result<Vec<(Piece, Option<SplitMatch>)>, RuntimeError> {
        if limit == Some(0) {
            return Ok(Vec::new());
        }
        let chars: Vec<char> = text.chars().collect();
        let grapheme_index = crate::builtins::grapheme_index::GraphemeIndex::build(text);
        // One target for the whole walk. Each `MatchTarget` copies the subject
        // and its char vector, so building one per separator made a regex split
        // O(separators x subject) -- 11.9 s on 80 KB against rakudo's 0.26 s
        // (#8247).
        let target = MatchTarget::new(text);
        let mut result = Vec::new();

        if text.is_empty() {
            result.push((Piece::Range(0, 0), None));
            return Ok(result);
        }

        let max_splits = limit.map(|l| if l > 0 { l - 1 } else { 0 });
        let mut splits_done = 0;
        // Where the current piece starts, and where the next separator is
        // looked for: past an empty one, so that it is not found again.
        let mut pos = 0;
        let mut search = SplitCursor { char_pos: 0, byte_pos: 0 };
        // Per splitter: `None` = not searched yet, `Some(None)` = no match at
        // or after the last search start (so none ever again), `Some(Some(m))`
        // = its first match at or after an earlier cursor, still valid while
        // `m.from >= pos` (matching runs against the one full-text target, so
        // a match's extent does not depend on where the search began).
        let mut next: Vec<Option<Option<CachedSplitMatch>>> =
            splitters.iter().map(|_| None).collect();

        loop {
            if let Some(max) = max_splits
                && splits_done >= max
            {
                let remaining: String = chars[pos..].iter().collect();
                result.push((Piece::Owned(remaining), None));
                return Ok(result);
            }

            // (abs_from, abs_to, idx) of the winning splitter's cached match.
            let mut best: Option<(usize, usize, usize)> = None;

            for (idx, splitter) in splitters.iter().enumerate() {
                let stale = match &next[idx] {
                    Some(Some(m)) => m.from < search.char_pos,
                    Some(None) => false,
                    None => true,
                };
                if stale && search.char_pos <= chars.len() {
                    next[idx] = Some(self.split_list_find(
                        splitter,
                        &target,
                        text,
                        &grapheme_index,
                        &chars,
                        search,
                    ));
                }
                let Some(Some(m)) = &next[idx] else { continue };
                if m.from < search.char_pos {
                    continue;
                }
                let is_better = match best {
                    None => true,
                    // A regex splitter wins a tie on length; a string splitter
                    // only by starting strictly earlier.
                    Some((bf, bt, _)) => {
                        m.from < bf
                            || (m.caps.is_some() && m.from == bf && (m.to - m.from) > (bt - bf))
                    }
                };
                if is_better {
                    best = Some((m.from, m.to, idx));
                }
            }

            // The winner is consumed: the cursor moves past its start, so its
            // cache slot would be stale anyway.
            match best.and_then(|(_, _, idx)| next[idx].take().flatten().map(|m| (idx, m))) {
                Some((
                    idx,
                    CachedSplitMatch {
                        from,
                        to,
                        byte_to,
                        matched,
                        caps,
                    },
                )) => {
                    let segment: String = chars[pos..from].iter().collect();
                    let is_regex = caps.is_some();
                    // A list reports the text of every separator, also of
                    // one a regex found.
                    let matched = if want_matches && is_regex {
                        Value::str(chars[from..to].iter().collect())
                    } else {
                        matched
                    };
                    result.push((
                        Piece::Owned(segment),
                        Some(SplitMatch {
                            from,
                            to,
                            matched,
                            splitter_index: idx,
                            is_regex,
                            match_obj: None,
                        }),
                    ));
                    pos = to;
                    // Where the match ended, which a `)>` moves `to` before.
                    let end = caps.as_ref().map_or(to, |caps| caps.cursor_pos());
                    let past: usize = chars[to..end].iter().map(|c| c.len_utf8()).sum();
                    search = SplitCursor { char_pos: end, byte_pos: byte_to + past };
                    let empty = caps.as_ref().map_or(to == from, |caps| end == caps.cursor_from());
                    if empty {
                        let here = grapheme_index.grapheme_at(text, byte_to);
                        let after = grapheme_index.byte_at(text, here + 1);
                        search = SplitCursor {
                            // Past the end when nothing follows.
                            char_pos: to + text[byte_to..after].chars().count().max(1),
                            byte_pos: after,
                        };
                    }
                    splits_done += 1;
                }
                None => {
                    let remaining: String = chars[pos..].iter().collect();
                    result.push((Piece::Owned(remaining), None));
                    return Ok(result);
                }
            }
        }
    }
}

/// One splitter's next match in [`Interpreter::split_by_regex_list`].
struct CachedSplitMatch {
    from: usize,
    to: usize,
    byte_to: usize,
    /// What `:v` reports for a string splitter (`Nil` for a regex one, whose
    /// separator Match is reported instead).
    matched: Value,
    /// `Some` exactly when the splitter is a regex.
    caps: Option<RegexCaptures>,
}

/// Character and byte offsets at the same split cursor.
#[derive(Clone, Copy)]
struct SplitCursor {
    char_pos: usize,
    byte_pos: usize,
}

impl Interpreter {
    /// First match of one list-form splitter at or after char `pos`.
    // Cost: O(n - pos) regex attempts, or O((n - pos) * m) for a string
    // splitter of m chars, n = chars of the invocant.
    fn split_list_find(
        &mut self,
        splitter: &Value,
        target: &MatchTarget,
        text: &str,
        grapheme_index: &crate::builtins::grapheme_index::GraphemeIndex,
        chars: &[char],
        cursor: SplitCursor,
    ) -> Option<CachedSplitMatch> {
        let caps = match splitter.view() {
            ValueView::Regex(p) => {
                self.regex_match_with_captures_from_target(&p, target, cursor.char_pos)
            }
            ValueView::RegexWithAdverbs(a) => {
                self.regex_match_with_captures_from_target(&a.pattern, target, cursor.char_pos)
            }
            _ => {
                let sep = splitter.to_string_value();
                if sep.is_empty() || cursor.byte_pos > text.len() {
                    return None;
                }
                let sep_chars: Vec<char> = sep.chars().collect();
                let from_byte = crate::builtins::grapheme_index::find_graphemes(
                    text,
                    grapheme_index,
                    cursor.byte_pos,
                    &sep,
                )?;
                let from = cursor.char_pos + text[cursor.byte_pos..from_byte].chars().count();
                let byte_to = from_byte + sep.len();
                // A `Str` splitter is reported as itself (shared, not copied).
                let matched = if matches!(splitter.view(), ValueView::Str(_)) {
                    splitter.clone()
                } else {
                    Value::str(sep)
                };
                return Some(CachedSplitMatch {
                    from,
                    to: from + sep_chars.len(),
                    byte_to,
                    matched,
                    caps: None,
                });
            }
        }?;
        let byte_from = cursor.byte_pos
            + chars[cursor.char_pos..caps.from]
                .iter()
                .map(|ch| ch.len_utf8())
                .sum::<usize>();
        let byte_to = byte_from
            + chars[caps.from..caps.to]
                .iter()
                .map(|ch| ch.len_utf8())
                .sum::<usize>();
        Some(CachedSplitMatch {
            from: caps.from,
            to: caps.to,
            byte_to,
            matched: Value::NIL,
            caps: Some(caps),
        })
    }
}

/// SplitMatch from the builtins split module (re-export for local use).
use crate::builtins::split::{Piece, SplitMatch};

