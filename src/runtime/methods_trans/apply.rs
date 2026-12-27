use super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

impl Interpreter {
    // Cost: O(n * (k + t + g*m)), n = chars of the text, k = from-chars of the
    // CharMap/CharClosure rules (linear `position` scan per char), t = total chars of
    // the token keys (each compared in place against `chars[i..]`), g = Regex rules
    // and m = the cost of one anchored regex attempt (all attempts share one
    // `MatchTarget` built once per call).
    pub(super) fn apply_trans_rules(
        &mut self,
        text: &str,
        rules: &[TransRule],
        squash: bool,
        delete: bool,
        complement: bool,
    ) -> Result<String, RuntimeError> {
        if complement {
            return self.apply_trans_complement(text, rules, squash, delete);
        }

        let chars: Vec<char> = text.chars().collect();
        let token_chars = trans_token_chars(rules);
        let target = trans_regex_target(rules, &chars);
        let mut result = String::new();
        let mut i = 0;
        let mut byte_pos = 0;
        let mut last_replacement: Option<String> = None;
        // Per rule, the match whose `<(` lies after the place it was tried at.

        while i < chars.len() {
            let (grapheme_end_byte, grapheme_len) = grapheme_at(text, byte_pos);
            let mut best_len = 0;
            let mut best_end_byte = byte_pos;
            let mut best_replacement = String::new();
            let mut best_closure: Option<(Value, String)> = None;
            let mut best_captures: Option<Vec<String>> = None;
            let mut found = false;
            // The first regex key that matches here without covering exactly
            // the text from here to its end: an empty match, or `<(` / `)>`.
            let mut narrowed: Option<(RegexCaptures, TokenReplacement)> = None;

            for (rule, rule_tokens) in rules.iter().zip(&token_chars) {
                match rule {
                    TransRule::CharMap {
                        from_chars,
                        to_chars,
                        cycle,
                    } => {
                        if grapheme_len == 1
                            && let Some(pos) = from_chars.iter().position(|&fc| fc == chars[i])
                            && 1 >= best_len
                        {
                            best_len = 1;
                            best_end_byte = grapheme_end_byte;
                            best_replacement = if pos < to_chars.len() {
                                to_chars[pos].to_string()
                            } else if delete || to_chars.is_empty() {
                                String::new()
                            } else if *cycle && !squash {
                                // Str=>Str form: cycle the replacement to the key
                                // length. Under `:squash` the form falls back to
                                // repeat-last so the squash collapse below reduces
                                // the run (`'123' => 'þð', :squash` => `þð`),
                                // matching `:delete`.
                                to_chars[pos % to_chars.len()].to_string()
                            } else {
                                // List form (or squashed Str=>Str): repeat the
                                // last replacement char.
                                to_chars.last().unwrap().to_string()
                            };
                            best_closure = None;
                            found = true;
                        }
                    }
                    TransRule::TokenMap { to_tokens, .. } => {
                        for (ti, token) in rule_tokens.iter().enumerate() {
                            let token_char_len = token.len();
                            if token_char_len > best_len
                                && chars[i..].starts_with(token)
                                && let Some(end_byte) =
                                    grapheme_end_after_chars(text, byte_pos, token_char_len)
                            {
                                best_len = token_char_len;
                                best_end_byte = end_byte;
                                best_replacement = if ti < to_tokens.len() {
                                    to_tokens[ti].clone()
                                } else if delete {
                                    String::new()
                                } else if !to_tokens.is_empty() {
                                    to_tokens.last().unwrap().clone()
                                } else {
                                    String::new()
                                };
                                best_closure = None;
                                found = true;
                            }
                        }
                    }
                    TransRule::Regex {
                        pattern,
                        replacement,
                    } => {
                        let caps = target.as_ref().and_then(|target| {
                            self.regex_match_with_captures_at_target(pattern, target, i)
                        });
                        let Some(caps) = caps else { continue };
                        if caps.from != i || caps.to == i || caps.narrowed_pos().is_some() {
                            narrowed.get_or_insert_with(|| (caps, TokenReplacement::Static(replacement.clone())));
                            continue;
                        }
                        if let Some(end_byte) =
                                grapheme_end_after_chars(text, byte_pos, caps.to - i)
                            && (caps.to - i) > best_len
                        {
                            best_len = caps.to - i;
                            best_end_byte = end_byte;
                            best_replacement = replacement.clone();
                            best_closure = None;
                            found = true;
                        }
                    }
                    TransRule::CharClosure {
                        from_chars,
                        closure,
                    } => {
                        if grapheme_len == 1
                            && from_chars.iter().any(|&fc| fc == chars[i])
                            && 1 >= best_len
                        {
                            best_len = 1;
                            best_end_byte = grapheme_end_byte;
                            let matched = chars[i].to_string();
                            best_closure = Some((closure.clone(), matched));
                            found = true;
                        }
                    }
                    TransRule::RegexClosure { pattern, closure } => {
                        let caps = target.as_ref().and_then(|target| {
                            self.regex_match_with_captures_at_target(pattern, target, i)
                        });
                        let Some(caps) = caps else { continue };
                        if caps.from != i || caps.to == i || caps.narrowed_pos().is_some() {
                            narrowed.get_or_insert_with(|| (caps, TokenReplacement::Closure(closure.clone())));
                            continue;
                        }
                        if let Some(end_byte) =
                                grapheme_end_after_chars(text, byte_pos, caps.to - i)
                            && (caps.to - i) > best_len
                        {
                            best_len = caps.to - i;
                            best_end_byte = end_byte;
                            let matched: String = chars[i..caps.to].iter().collect();
                            best_captures = Some(
                                caps.positional
                                    .iter()
                                    .map(|slot| caps.slot_text(slot))
                                    .collect::<Vec<String>>(),
                            );
                            best_closure = Some((closure.clone(), matched));
                            found = true;
                        }
                    }
                    TransRule::TokenClosureMap { to_values, .. } => {
                        for (ti, token) in rule_tokens.iter().enumerate() {
                            let token_char_len = token.len();
                            if token_char_len > best_len
                                && chars[i..].starts_with(token)
                                && let Some(end_byte) =
                                    grapheme_end_after_chars(text, byte_pos, token_char_len)
                            {
                                best_len = token_char_len;
                                best_end_byte = end_byte;
                                let matched: String = token.iter().collect();
                                match to_values.get(ti) {
                                    Some(TokenReplacement::Closure(closure)) => {
                                        best_closure = Some((closure.clone(), matched));
                                        found = true;
                                    }
                                    Some(TokenReplacement::Static(s)) => {
                                        best_replacement = s.clone();
                                        best_closure = None;
                                        found = true;
                                    }
                                    None => {
                                        best_replacement = String::new();
                                        best_closure = None;
                                        found = true;
                                    }
                                }
                            }
                        }
                    }
                }
            }

            if found && best_len > 0 {
                let replacement = if let Some((closure, _matched)) = best_closure {
                    self.call_closure_for_trans(&closure, &_matched, best_captures.as_deref())?
                } else {
                    best_replacement
                };
                if squash {
                    if last_replacement.as_deref() != Some(&replacement) {
                        result.push_str(&replacement);
                        last_replacement = Some(replacement);
                    }
                } else {
                    result.push_str(&replacement);
                    last_replacement = Some(replacement);
                }
                i += best_len;
                byte_pos = best_end_byte;
            } else if let Some((caps, pin)) = narrowed {
                let end = if caps.cursor_pos() > i { caps.cursor_pos() } else { i + grapheme_len };
                let replacement = self.narrowed_trans_text(&caps, &pin, &chars)?;
                result.extend(&chars[i..caps.from]);
                if caps.from > i {
                    last_replacement = None;
                }
                if !squash || last_replacement.as_deref() != Some(&replacement) {
                    result.push_str(&replacement);
                }
                result.extend(&chars[caps.to..end]);
                last_replacement = (end == caps.to).then_some(replacement);
                byte_pos += chars[i..end].iter().map(|c| c.len_utf8()).sum::<usize>();
                i = end;
            } else {
                result.push_str(&text[byte_pos..grapheme_end_byte]);
                last_replacement = None;
                i += grapheme_len;
                byte_pos = grapheme_end_byte;
            }
        }

        // A key that matches the empty text (`/x?/`, `/$/`) does so at the end too.
        if let Some(target) = &target
            && !chars.is_empty()
        {
            for rule in rules {
                let (pattern, pin) = match rule {
                    TransRule::Regex {
                        pattern,
                        replacement,
                    } => (pattern, TokenReplacement::Static(replacement.clone())),
                    TransRule::RegexClosure { pattern, closure } => {
                        (pattern, TokenReplacement::Closure(closure.clone()))
                    }
                    _ => continue,
                };
                if let Some(caps) =
                    self.regex_match_with_captures_at_target(pattern, target, chars.len())
                {
                    let replacement = self.narrowed_trans_text(&caps, &pin, &chars)?;
                    if !squash || last_replacement.as_deref() != Some(&replacement) {
                        result.push_str(&replacement);
                    }
                    break;
                }
            }
        }

        Ok(result)
    }

    /// What replaces a regex key's match `caps`.
    // Cost: O(m) for a text, m = its length; a closure's call otherwise.
    fn narrowed_trans_text(
        &mut self,
        caps: &RegexCaptures,
        pin: &TokenReplacement,
        chars: &[char],
    ) -> Result<String, RuntimeError> {
        match pin {
            TokenReplacement::Static(text) => Ok(text.clone()),
            TokenReplacement::Closure(closure) => {
                let matched: String = chars[caps.from..caps.to].iter().collect();
                let captures: Vec<String> = caps
                    .positional
                    .iter()
                    .map(|slot| caps.slot_text(slot))
                    .collect();
                self.call_closure_for_trans(closure, &matched, Some(&captures))
            }
        }
    }

    /// Call a closure for trans replacement, setting up $_ and $0, $1, etc.
    fn call_closure_for_trans(
        &mut self,
        closure: &Value,
        matched: &str,
        captures: Option<&[String]>,
    ) -> Result<String, RuntimeError> {
        // Build the topic ($_) value: if we have captures, create a Match object
        // so that $_[0] etc. work; otherwise just use the matched string.
        let topic = if let Some(caps) = captures {
            // Set positional captures ($0, $1, ...) as well
            for (idx, cap) in caps.iter().enumerate() {
                self.env_mut()
                    .insert(idx.to_string(), Value::str(cap.clone()));
            }
            Value::make_match_object_with_captures(
                0,
                matched.len() as i64,
                caps,
                &std::collections::HashMap::new(),
                crate::runtime::MatchTarget::new(matched),
            )
        } else {
            Value::str(matched.to_string())
        };

        // Set $_ to the matched text (or Match object) before calling the closure
        let old_topic = self.env().get("_").cloned();
        // A regex rule's closure also sees the match as `$/`.
        let old_match = captures
            .is_some()
            .then(|| self.env_mut().publish_match_var(topic.clone()));
        self.env_mut().insert("_".to_string(), topic.clone());

        let result = self.call_sub_value(closure.clone(), vec![topic]);
        if let Some(old) = old_match {
            self.env_mut().restore_match_var(old);
        }
        let result = result?;

        // Restore previous $_
        if let Some(old) = old_topic {
            self.env_mut().insert("_".to_string(), old);
        } else {
            self.env_mut().remove("_");
        }

        Ok(result.to_string_value())
    }

    /// `:complement`: the text between the matches is replaced, a match stays.
    /// A stretch takes the replacement of the match before it, the first one
    /// that of the first key; the one after the last match takes what the last
    /// stretch between two matches would have. A closure is called with the
    /// match that ends the stretch.
    // Cost: O(n * (k + t + g*m)), same shape as `apply_trans_rules`.
    fn apply_trans_complement(
        &mut self,
        text: &str,
        rules: &[TransRule],
        squash: bool,
        delete: bool,
    ) -> Result<String, RuntimeError> {
        let chars: Vec<char> = text.chars().collect();
        let subject = TransSubject {
            text,
            tokens: trans_token_chars(rules),
            target: trans_regex_target(rules, &chars),
            chars,
            rules,
        };
        let mut result = String::new();
        let mut previous = pin_of(&rules[0], 0, delete);
        let mut last: Option<(TokenReplacement, TransMatch)> = None;
        let mut i = 0;
        let mut byte_pos = 0;
        let mut stretch = 0;
        while i < subject.chars.len() {
            let Some(found) = self.complement_match(&subject, i, byte_pos) else {
                let (end_byte, len) = grapheme_at(text, byte_pos);
                i += len;
                byte_pos = end_byte;
                stretch += 1;
                continue;
            };
            let pin = pin_of(&rules[found.rule], found.key, delete);
            let filler = std::mem::replace(&mut previous, pin);
            let end_byte = byte_pos + found.text.len();
            if stretch > 0 {
                let filler = self.pin_text(&filler, Some(&found))?;
                result.push_str(&filler.repeat(if squash { 1 } else { stretch }));
                stretch = 0;
            }
            result.push_str(&found.text);
            i += found.len;
            byte_pos = end_byte;
            last = Some((filler, found));
        }
        if stretch > 0 {
            let filler = match &last {
                Some((pin, found)) => self.pin_text(pin, Some(found))?,
                None => self.pin_text(&previous, None)?,
            };
            result.push_str(&filler.repeat(if squash { 1 } else { stretch }));
        }
        Ok(result)
    }

    /// The text a replacement stands for, a closure called with `found`.
    fn pin_text(
        &mut self,
        pin: &TokenReplacement,
        found: Option<&TransMatch>,
    ) -> Result<String, RuntimeError> {
        match pin {
            TokenReplacement::Static(text) => Ok(text.clone()),
            TokenReplacement::Closure(closure) => self.call_closure_for_trans(
                closure,
                found.map_or("", |found| &found.text),
                found.and_then(|found| found.captures.as_deref()),
            ),
        }
    }

    /// The longest key of the rules that matches at char `i`.
    // Cost: O(k + t + g*m), as one step of `apply_trans_rules`.
    fn complement_match(
        &mut self,
        subject: &TransSubject,
        i: usize,
        byte_pos: usize,
    ) -> Option<TransMatch> {
        let rest = &subject.chars[i..];
        let mut best: Option<TransMatch> = None;
        for (rule, (kind, tokens)) in subject.rules.iter().zip(&subject.tokens).enumerate() {
            let longest = best.as_ref().map_or(0, |found| found.len);
            let mut take = |key, len, captures| {
                if let Some(end) = grapheme_end_after_chars(subject.text, byte_pos, len) {
                    best = Some(TransMatch {
                        rule,
                        key,
                        len,
                        text: subject.text[byte_pos..end].to_string(),
                        captures,
                    });
                }
            };
            match kind {
                TransRule::CharMap { from_chars, .. }
                | TransRule::CharClosure { from_chars, .. } => {
                    if longest == 0
                        && let Some(key) = from_chars.iter().position(|c| *c == rest[0])
                    {
                        take(key, 1, None);
                    }
                }
                TransRule::TokenMap { .. } | TransRule::TokenClosureMap { .. } => {
                    let found = tokens
                        .iter()
                        .enumerate()
                        .filter(|(_, token)| token.len() > longest && rest.starts_with(token))
                        .rev()
                        .max_by_key(|(_, token)| token.len());
                    if let Some((key, token)) = found {
                        take(key, token.len(), None);
                    }
                }
                TransRule::Regex { pattern, .. } | TransRule::RegexClosure { pattern, .. } => {
                    if let Some(target) = &subject.target
                        && let Some(caps) =
                            self.regex_match_with_captures_at_target(pattern, target, i)
                        && caps.from == i
                        && caps.to - i > longest
                    {
                        let captures = caps.positional.iter().map(|slot| caps.slot_text(slot));
                        take(0, caps.to - i, Some(captures.collect()));
                    }
                }
            }
        }
        best
    }
}

/// The text `.trans` works on, with its rules.
struct TransSubject<'a> {
    text: &'a str,
    chars: Vec<char>,
    rules: &'a [TransRule],
    /// See `trans_token_chars`.
    tokens: Vec<Vec<Vec<char>>>,
    target: Option<crate::runtime::MatchTarget>,
}

/// A match of one key of a rule.
struct TransMatch {
    rule: usize,
    key: usize,
    /// In codepoints.
    len: usize,
    text: String,
    captures: Option<Vec<String>>,
}

/// The replacement of key number `key` of `rule`; a key past the end of the
/// replacements takes the last of them, or nothing under `:delete`.
fn pin_of(rule: &TransRule, key: usize, delete: bool) -> TokenReplacement {
    fn nth<T>(list: &[T], key: usize, delete: bool) -> Option<&T> {
        list.get(key).or_else(|| list.last().filter(|_| !delete))
    }
    let text = match rule {
        TransRule::CharMap { to_chars, .. } => nth(to_chars, key, delete).map(char::to_string),
        TransRule::TokenMap { to_tokens, .. } => nth(to_tokens, key, delete).cloned(),
        TransRule::Regex { replacement, .. } => Some(replacement.clone()),
        TransRule::CharClosure { closure, .. } | TransRule::RegexClosure { closure, .. } => {
            return TokenReplacement::Closure(closure.clone());
        }
        TransRule::TokenClosureMap { to_values, .. } => match nth(to_values, key, delete) {
            Some(TokenReplacement::Closure(closure)) => {
                return TokenReplacement::Closure(closure.clone());
            }
            Some(TokenReplacement::Static(text)) => Some(text.clone()),
            None => None,
        },
    };
    TokenReplacement::Static(text.unwrap_or_default())
}

/// The byte and char length of the grapheme beginning at a known boundary.
// Cost: O(g), g = chars in the grapheme.
fn grapheme_at(text: &str, from_byte: usize) -> (usize, usize) {
    let (start, grapheme) = crate::builtins::grapheme_index::Units::from(text, from_byte)
        .next()
        .expect("a loop position is before the end of the subject");
    (start + grapheme.len(), grapheme.chars().count())
}

/// The byte offset after `char_count` codepoints, if that offset is a
/// grapheme boundary.
// Cost: O(g), g = chars traversed to reach the requested boundary.
fn grapheme_end_after_chars(text: &str, from_byte: usize, char_count: usize) -> Option<usize> {
    if char_count == 0 {
        return Some(from_byte);
    }
    let mut consumed = 0;
    for (start, grapheme) in crate::builtins::grapheme_index::Units::from(text, from_byte) {
        consumed += grapheme.chars().count();
        if consumed == char_count {
            return Some(start + grapheme.len());
        }
        if consumed > char_count {
            return None;
        }
    }
    None
}

/// The token keys of every rule as char slices, one entry per rule (empty for a
/// rule without tokens), so each position compares them in place against
/// `chars[i..]` instead of copying the rest of the subject into a `String`.
// Cost: O(t), t = total chars of the token keys.
fn trans_token_chars(rules: &[TransRule]) -> Vec<Vec<Vec<char>>> {
    rules
        .iter()
        .map(|rule| match rule {
            TransRule::TokenMap { from_tokens, .. }
            | TransRule::TokenClosureMap { from_tokens, .. } => from_tokens
                .iter()
                .map(|token| token.chars().collect())
                .collect(),
            _ => Vec::new(),
        })
        .collect()
}

/// One `MatchTarget` for the whole call when any rule is a Regex key, shared by
/// the anchored attempt at every position (building it per position made a
/// Regex key O(n^2), #9142).
// Cost: O(n) when a Regex rule is present, O(r) otherwise, r = rules.
fn trans_regex_target(rules: &[TransRule], chars: &[char]) -> Option<crate::runtime::MatchTarget> {
    rules
        .iter()
        .any(|rule| {
            matches!(
                rule,
                TransRule::Regex { .. } | TransRule::RegexClosure { .. }
            )
        })
        .then(|| crate::runtime::MatchTarget::from_chars(chars))
}
