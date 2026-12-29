use super::*;

mod apply;
mod rules;

/// A single translation rule used by `.trans`.
enum TransRule {
    /// Character-by-character mapping (from tr///‐style string pairs).
    CharMap {
        from_chars: Vec<char>,
        to_chars: Vec<char>,
        /// When the replacement is shorter than the key: `true` cycles the
        /// replacement (the Str=>Str first-multi form, `'123' => 'þð'` gives
        /// `þðþ`), `false` repeats the last replacement char (the list form).
        cycle: bool,
    },
    /// Multi-character token mapping (from array pairs).
    TokenMap {
        from_tokens: Vec<String>,
        to_tokens: Vec<String>,
    },
    /// Regex-based replacement (static string).
    Regex {
        pattern: String,
        replacement: String,
    },
    /// Character-based mapping with closure replacement.
    CharClosure {
        from_chars: Vec<char>,
        closure: Value,
    },
    /// Regex-based replacement with closure.
    RegexClosure { pattern: String, closure: Value },
    /// Multi-character token mapping where some (or all) replacements are closures.
    /// Each entry in `to_values` is either a static string or a closure.
    TokenClosureMap {
        from_tokens: Vec<String>,
        to_values: Vec<TokenReplacement>,
    },
}

impl TransRule {
    /// Whether every key of the rule is one character with a fixed replacement.
    /// Rakudo looks such keys up in a table; one longer key (or a regex, or a
    /// closure) anywhere in the call makes it split the text instead.
    // Cost: O(k), k = keys.
    fn looks_up_characters(&self) -> bool {
        match self {
            TransRule::CharMap { .. } => true,
            TransRule::TokenMap { from_tokens, .. } => from_tokens
                .iter()
                .all(|token| token.chars().nth(1).is_none()),
            _ => false,
        }
    }

    /// Keeps the last of several equal keys, or the `first`: that one's
    /// replacement counts in the list form, and with `:delete` in every form.
    // Cost: O(k), k = keys.
    fn settle_repeated_keys(&mut self, delete: bool, first: bool) {
        match self {
            TransRule::CharMap {
                from_chars,
                to_chars,
                cycle,
            } if delete || !*cycle => keep_one_of_each(from_chars, to_chars, delete, first),
            TransRule::TokenMap {
                from_tokens,
                to_tokens,
            } => keep_one_of_each(from_tokens, to_tokens, delete, first),
            _ => {}
        }
    }
}

/// Drops every key of `from` that comes again later (earlier with `first`),
/// with its replacement.
// Cost: O(k), k = keys.
fn keep_one_of_each<T: Clone + Eq + std::hash::Hash>(
    from: &mut Vec<T>,
    to: &mut Vec<T>,
    delete: bool,
    first: bool,
) {
    let mut last = std::collections::HashMap::new();
    for (at, key) in from.iter().enumerate() {
        if !(first && last.contains_key(key)) {
            last.insert(key.clone(), at);
        }
    }
    if last.len() == from.len() {
        return;
    }
    // The keys past the replacements take the last one, or none.
    if !delete && let Some(fill) = to.last().cloned() {
        to.resize(from.len().max(to.len()), fill);
    }
    let kept: Vec<usize> = (0..from.len()).filter(|at| last[&from[*at]] == *at).collect();
    // A key without a replacement is deleted: those with one go first, so that
    // the two lists still pair up.
    let (paired, bare): (Vec<usize>, Vec<usize>) = kept.into_iter().partition(|at| *at < to.len());
    let keys = paired.iter().chain(&bare).map(|at| from[*at].clone()).collect();
    *to = paired.iter().map(|at| to[*at].clone()).collect();
    *from = keys;
}

/// Whether a named argument of `.trans` is an adverb, not a change.
// Cost: O(1).
fn is_trans_adverb(name: &str) -> bool {
    matches!(
        name,
        "s" | "squash" | "d" | "delete" | "c" | "complement"
    )
}

/// A replacement value for a token: either a static string or a closure to call.
#[derive(Clone)]
enum TokenReplacement {
    Static(String),
    Closure(Value),
}

/// A Seq/Slip key or value in a `.trans` pair is list-like; materialize it to
/// an Array so the list-form dispatch recognizes it (`"abc".comb => 1..2`).
/// Any other value is returned unchanged (Arc-cheap clone).
fn normalize_trans_operand(v: &Value) -> Value {
    // Decontainerize first: `"...".trans(%matcher.pairs)` feeds `trans` pairs
    // whose value is the hash element's own `Scalar` container (ADR-0036 slice
    // 3), and every test below asks what the operand *is* — `is_closure`, the
    // Regex/Array/Range shape match — which a `ContainerRef` would answer `no`
    // to, silently turning a closure replacement into a stringified one
    // (roast/S05-transliteration/with-closure.t).
    let v = v.deref_container().deitemize_element();
    match v.view() {
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            Value::array(items.to_vec())
        }
        ValueView::Slip(items) => Value::array(items.to_vec()),
        _ => v.clone(),
    }
}

/// Expand a tr-style spec string: `a..e` is every character from `a` to `e`,
/// `a..c..e` too, and `o..e`, which runs backwards, is `e` alone. A `..` at
/// either end of the string is two dots.
///
/// Splits `spec` into Raku characters (extended grapheme clusters), not raw
/// Unicode codepoints, so a from/to pair whose alphabets each contain
/// combining-mark graphemes (e.g. `ſ̣`) stays index-aligned between the two
/// sides even when the marks fall at different string offsets in each
/// (`Acme::Text::UpsideDown`'s `$up`/`$down` alphabets do exactly this —
/// splitting by codepoint desynced every position after the first mark).
// Cost: O(n + r), n = characters of `spec`, r = characters its ranges make.
fn expand_trans_spec(spec: &str) -> Vec<String> {
    let units = crate::builtins::string_pos::grapheme_units(spec);
    let code = |unit: &str| unit.chars().next().map_or(0, u32::from);
    let mut result: Vec<String> = Vec::new();
    // The first character that is not in `result` yet: it may start a range.
    let mut pending = 0;
    let mut dots = 1;
    while dots + 2 < units.len() {
        if units[dots] != "." || units[dots + 1] != "." {
            dots += 1;
            continue;
        }
        result.extend(units[pending..dots - 1].iter().map(|unit| unit.to_string()));
        // The last character of the range may start the next one.
        let range = code(units[dots - 1])..code(units[dots + 2]);
        result.extend(range.filter_map(char::from_u32).map(String::from));
        pending = dots + 2;
        dots = pending + 1;
    }
    result.extend(units[pending..].iter().map(|unit| unit.to_string()));
    result
}

/// Convert a Value to a list of strings (for collection-based trans pairs).
/// Nested list-like values are flattened, Ranges are iterated, and strings are
/// expanded via `expand_trans_spec`. `Str.trans` accepts a Pair whose key and
/// value can be nested collections, as in the Rosetta Code Rot-13 example.
fn value_to_string_list(v: &Value) -> Vec<String> {
    match v.view() {
        ValueView::Array(items, ..) => items
            .iter()
            .flat_map(trans_collection_item_to_strings)
            .collect(),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => items
            .iter()
            .flat_map(trans_collection_item_to_strings)
            .collect(),
        ValueView::Slip(items) => items
            .iter()
            .flat_map(trans_collection_item_to_strings)
            .collect(),
        // `expand_trans_spec` already splits by grapheme (`grapheme_units`),
        // which treats `\r\n` as one unit the same way the regex engine's
        // `can_start_a_longer_grapheme` does — so a literal `"\r\n"`
        // replacement value survives here whole, rather than being split into
        // `['\r', '\n']` and truncated to just `"\r"` when zipped against a
        // single-character key (LWP::Simple's `q:to/END/.trans: ["\n" =>
        // "\r\n"]` built its whole HTTP response with exactly that idiom).
        ValueView::Str(s) => expand_trans_spec(&s),
        // Handle Range types by iterating their elements
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => {
            let items = crate::runtime::utils::value_to_list(v);
            items.iter().map(|i| i.to_string_value()).collect()
        }
        _ => {
            let s = v.to_string_value();
            expand_trans_spec(&s)
        }
    }
}

/// What a collection-valued key is replaced with, one entry for each of its
/// elements in order. Among regexes (`among_regexes`) a string is the
/// replacement of every element, except with `:delete`, which pairs its
/// characters off like a list.
// Cost: O(m), m = the length of the replacement side.
fn replacements(value: &Value, delete: bool, among_regexes: bool) -> Vec<TokenReplacement> {
    match value.view() {
        _ if is_closure(value) => vec![TokenReplacement::Closure(value.clone())],
        ValueView::Array(items, ..) => items
            .iter()
            .flat_map(|item| {
                if is_closure(item) {
                    vec![TokenReplacement::Closure(item.clone())]
                } else {
                    trans_collection_item_to_strings(item)
                        .into_iter()
                        .map(TokenReplacement::Static)
                        .collect()
                }
            })
            .collect(),
        ValueView::Str(text) if among_regexes && !delete => {
            vec![TokenReplacement::Static(text.to_string())]
        }
        _ => value_to_string_list(value)
            .into_iter()
            .map(TokenReplacement::Static)
            .collect(),
    }
}

/// Repeat the last of `to` up to `len` entries; with `:delete` the elements
/// without a replacement of their own are removed instead.
// Cost: O(len).
fn fill_up(to: &mut Vec<TokenReplacement>, len: usize, delete: bool) {
    let rest = to
        .last()
        .filter(|_| !delete)
        .cloned()
        .unwrap_or(TokenReplacement::Static(String::new()));
    to.resize(to.len().max(len), rest);
}

/// Expand one item from a collection-valued trans operand. Strings inside a
/// collection are tokens (so `['el'] => ['ip']` remains a two-character token
/// mapping); nested collections and ranges are expanded structurally.
fn trans_collection_item_to_strings(item: &Value) -> Vec<String> {
    let item = item.clone().deitemize_element();
    match item.view() {
        ValueView::Array(..)
        | ValueView::Seq(..)
        | ValueView::HyperSeq(..)
        | ValueView::RaceSeq(..)
        | ValueView::Slip(..) => value_to_string_list(&item),
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => crate::runtime::utils::value_to_list(&item)
            .iter()
            .map(|value| value.to_string_value())
            .collect(),
        _ => vec![item.to_string_value()],
    }
}

/// Check if a value is a callable closure (Sub/Block).
fn is_closure(v: &Value) -> bool {
    matches!(
        v.view(),
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
    )
}

fn regex_value_pattern(v: &Value) -> Option<String> {
    match v.view() {
        ValueView::Regex(pattern) => Some(pattern.to_string()),
        ValueView::RegexWithAdverbs(adverbs) => Some(adverbs.pattern.to_string()),
        _ => None,
    }
}

impl Interpreter {
    /// A key or a replacement of `.trans` with each `Cool` object, alone or in
    /// a list, as its string.
    // Cost: O(k) tag tests for k elements, plus the `Str` calls.
    fn trans_operand_texts(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        // `($c, "c")` keeps the item container of `$c`.
        let is_object = |v: &Value| {
            matches!(
                v.clone().deitemize_element().view(),
                ValueView::Instance { .. }
            )
        };
        if is_object(&operand) {
            return if self.type_matches_value("Cool", &operand) {
                self.text_of_object(&operand)
            } else {
                Err(self.str_trans_illegal_key_error(&Value::package(crate::symbol::wk::any())))
            };
        }
        let items = match operand.view() {
            ValueView::Array(items, _) if items.iter().any(is_object) => items.to_vec(),
            _ => return Ok(operand),
        };
        let mut texts = Vec::with_capacity(items.len());
        for item in items {
            let item = item.deitemize_element();
            texts.push(if is_object(&item) && self.type_matches_value("Cool", &item) {
                self.text_of_object(&item)?
            } else {
                item
            });
        }
        Ok(Value::array(texts))
    }

    // Cost: O(k + t) to build the rules (k = expanded from-chars, t = token chars),
    // then `apply_trans_rules` / `apply_trans_complement` (see there).
    pub(crate) fn dispatch_trans(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let text = target.to_string_value();

        let mut rules: Vec<TransRule> = Vec::new();
        let mut squash = false;
        let mut complement = false;

        // Flatten top-level array args that contain pairs.
        // e.g. .trans: (/\@/ => "-",), :c  passes (pair,) as an Array arg.
        let mut flat_args: Vec<Value> = Vec::new();
        for arg in args {
            // A Hash/Map argument (`$str.trans(%map)`) is its pairs, as in
            // rakudo, where `trans` takes `*@changes` and a Map flattens.
            if let ValueView::Hash(map) = arg.view() {
                for (key, value) in map.iter() {
                    // A `ValuePair`, not a named `Pair`: a Hash key spelled `s`, `d`
                    // or `c` is a string to translate, not the `:s`/`:d`/`:c`
                    // adverb.
                    flat_args.push(Value::value_pair(Value::str(key.to_string()), value.clone()));
                }
                continue;
            }
            // `.pairs`/`.list` now yield a Seq, so accept Array/Seq/Slip alike.
            if let Some(items) = arg.as_list_items() {
                // An element may be the container of a variable (`($p, $q)`).
                let items: Vec<Value> = items.iter().map(Value::deref_container).collect();
                let all_pairs = items
                    .iter()
                    .all(|v| matches!(v.view(), ValueView::Pair(..) | ValueView::ValuePair(..)));
                if all_pairs && !items.is_empty() {
                    flat_args.extend(items);
                    continue;
                }
            }
            flat_args.push(arg.clone());
        }

        // How a list is paired off depends on `:delete`, wherever it is written.
        let delete = flat_args
            .iter()
            .rev()
            .find_map(|arg| match arg.view() {
                ValueView::Pair(key, value) if matches!(key.as_str(), "d" | "delete") => {
                    Some(value.truthy())
                }
                _ => None,
            })
            .unwrap_or(false);
        // The changes, without the adverbs. A replacement that is a type
        // object replaces nothing when it is the only change, and is refused
        // among several.
        let changes = flat_args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(key, _) if is_trans_adverb(key)))
            .count();
        for arg in &flat_args {
            let replacement = match arg.view() {
                ValueView::Pair(key, value) if !is_trans_adverb(key) => value.deref_container(),
                ValueView::ValuePair(_, value) => value.deref_container(),
                _ => Value::TRUE,
            };
            let nothing = |v: &Value| v.is_nil() || matches!(v.view(), ValueView::Package(_));
            if nothing(&replacement) && changes == 1 {
                return Ok(Value::str(text));
            }
            if nothing(&replacement)
                || replacement.as_list_items().is_some_and(|items| items.iter().any(nothing))
            {
                return Err(
                    self.str_trans_illegal_key_error(&Value::package(crate::symbol::wk::any()))
                );
            }
        }
        for arg in &flat_args {
            if let ValueView::Pair(key, value) = arg.view() {
                // Same decontainerization as the `ValuePair` arm below: the
                // value may be an element's own container (ADR-0036 slice 3).
                let value = &value.deref_container();
                match key.as_str() {
                    "s" | "squash" => {
                        squash = value.truthy();
                        continue;
                    }
                    "d" | "delete" => continue,
                    "c" | "complement" => {
                        complement = value.truthy();
                        continue;
                    }
                    _ => {}
                }
                // Check if the value is a closure
                if is_closure(value) {
                    let from_chars: Vec<char> = expand_trans_spec(key)
                        .iter()
                        .filter_map(|s| s.chars().next())
                        .collect();
                    rules.push(TransRule::CharClosure {
                        from_chars,
                        closure: value.clone(),
                    });
                } else {
                    rules.push(self.parse_trans_pair(key, value));
                }
            } else if let ValueView::ValuePair(key, value) = arg.view() {
                // A Seq/Slip key or value (e.g. from `"abc".comb`) is list-like;
                // materialize it to an Array so the list-form dispatch below
                // recognizes it instead of stringifying the whole sequence.
                let key = self.regex_operand_after_wrappers(key.clone(), &text)?;
                let key_norm = self.regex_routine_as_regex_value(
                    normalize_trans_operand(&key),
                );
                let key_norm = self.trans_operand_texts(key_norm)?;
                // An object to replace with that is no text.
                let replacement = value.deref_container();
                if replacement.is_instance_value()
                    && !self.type_matches_value("Cool", &replacement)
                {
                    return Err(self.str_trans_invalid_arg_error(&replacement));
                }
                let value_norm = self.trans_operand_texts(normalize_trans_operand(value))?;
                let key = &key_norm;
                let value = &value_norm;
                // For ValuePair, the key preserves its original type
                if let Some(pattern) = regex_value_pattern(key) {
                    if is_closure(value) {
                        rules.push(TransRule::RegexClosure {
                            pattern,
                            closure: value.clone(),
                        });
                    } else {
                        rules.push(TransRule::Regex {
                            pattern,
                            replacement: value.to_string_value(),
                        });
                    }
                } else if matches!(
                    key.view(),
                    ValueView::Array(..)
                        | ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. }
                ) {
                    // A from-side element that is neither a Str nor a Regex
                    // (e.g. an `Any` object via `[Any.new]`) is an illegal
                    // substitution key.
                    if let ValueView::Array(items, ..) = key.view()
                        && let Some(bad) = items.iter().find(|v| {
                            matches!(v.view(), ValueView::Instance { .. } | ValueView::Package(_))
                        })
                    {
                        return Err(self.str_trans_illegal_key_error(bad));
                    }
                    let has_closures = is_closure(value)
                        || matches!(value.view(), ValueView::Array(items, ..) if items.iter().any(is_closure));
                    let regexes_among = match key.view() {
                        ValueView::Array(items, ..)
                            if items.iter().any(|v| regex_value_pattern(v).is_some()) =>
                        {
                            Some(items.to_vec())
                        }
                        _ => None,
                    };
                    if let Some(items) = regexes_among {
                        let mut to = replacements(value, delete, true);
                        fill_up(&mut to, items.len(), delete);
                        for (item, to) in items.iter().zip(to) {
                            rules.push(match (regex_value_pattern(item), to) {
                                (Some(pattern), TokenReplacement::Closure(closure)) => {
                                    TransRule::RegexClosure { pattern, closure }
                                }
                                (Some(pattern), TokenReplacement::Static(replacement)) => {
                                    TransRule::Regex { pattern, replacement }
                                }
                                (None, TokenReplacement::Static(to)) => TransRule::TokenMap {
                                    from_tokens: vec![item.to_string_value()],
                                    to_tokens: vec![to],
                                },
                                (None, closure) => TransRule::TokenClosureMap {
                                    from_tokens: vec![item.to_string_value()],
                                    to_values: vec![closure],
                                },
                            });
                        }
                    } else if has_closures {
                        let from_tokens = value_to_string_list(key);
                        let mut to_values = replacements(value, delete, false);
                        fill_up(&mut to_values, from_tokens.len(), delete);
                        rules.push(TransRule::TokenClosureMap {
                            from_tokens,
                            to_values,
                        });
                    } else {
                        let from_list = value_to_string_list(key);
                        let to_list = value_to_string_list(value);
                        // Decide CharMap vs TokenMap based on element lengths
                        let has_multichar = from_list.iter().any(|s| s.chars().count() > 1)
                            || to_list.iter().any(|s| s.chars().count() > 1);
                        if has_multichar {
                            rules.push(TransRule::TokenMap {
                                from_tokens: from_list,
                                to_tokens: to_list,
                            });
                        } else {
                            let from_chars: Vec<char> =
                                from_list.iter().filter_map(|s| s.chars().next()).collect();
                            let to_chars: Vec<char> =
                                to_list.iter().filter_map(|s| s.chars().next()).collect();
                            rules.push(TransRule::CharMap {
                                from_chars,
                                to_chars,
                                cycle: false,
                            });
                        }
                    }
                } else if is_closure(value) {
                    // String key + closure value
                    let key_str = key.to_string_value();
                    let from_chars: Vec<char> = expand_trans_spec(&key_str)
                        .iter()
                        .filter_map(|s| s.chars().next())
                        .collect();
                    rules.push(TransRule::CharClosure {
                        from_chars,
                        closure: value.clone(),
                    });
                } else {
                    let key_str = key.to_string_value();
                    rules.push(self.parse_trans_pair(&key_str, value));
                }
            } else {
                // Only Pair objects are valid positional arguments to .trans
                // (e.g. `"a".trans(rx/a/)` passes a bare Regex).
                return Err(self.str_trans_invalid_arg_error(arg));
            }
        }

        if rules.is_empty() {
            return Ok(Value::str(text));
        }

        // The table keeps the last of equal keys, the split finds the first.
        let first = squash || !rules.iter().all(TransRule::looks_up_characters);
        if !complement {
            for rule in &mut rules {
                rule.settle_repeated_keys(delete, first);
            }
        }

        let result = self.apply_trans_rules(&text, &rules, squash, delete, complement, first)?;
        Ok(Value::str(result))
    }
}
