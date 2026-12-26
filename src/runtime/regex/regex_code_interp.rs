//! Matching [`RegexAtom::CodeInterp`]: a `$( code )` / `@( code )`
//! contextualizer interpolation, evaluated when the atom is matched.
//!
//! The interpolation pre-pass (`Interpreter::interpolate_regex_scalars`) used
//! to evaluate these while it built the pattern text, in a scratch
//! interpreter: the regex parser only has `&self`, so it could not run code
//! on the caller (#10157). The pre-pass now leaves the code in the text, the
//! structural parser lowers it to a `CodeInterp` atom, and the matcher —
//! which holds `&mut self` — runs it here through
//! [`Interpreter::run_regex_sub_eval`]. That is also when Rakudo runs it: the
//! atom compiles to code evaluated at the cursor, so it sees the match state
//! and the regex's installed closure scope.

use super::super::*;
use super::regex_alias_var_call::InterpCallCase;
pub(in crate::runtime) use crate::regex_syntax::code_interp::code_interp_close;


/// The regex source a code interpolation answered, and the scope a `Regex`
/// value closed over.
pub(super) type InterpolatedSource = (String, Option<std::sync::Arc<crate::value::ValueMap>>);

/// `parsed`, matched in the scope the interpolated `Regex` closed over.
// Cost: O(1) without a scope; else the clone of the pattern's top level.
pub(super) fn scoped_interpolation(
    parsed: std::sync::Arc<RegexPattern>,
    scope: Option<std::sync::Arc<crate::value::ValueMap>>,
) -> std::sync::Arc<RegexPattern> {
    match scope {
        Some(scope) => std::sync::Arc::new(RegexPattern::single_token(
            RegexAtom::CaptureIsolatedGroupScoped((*parsed).clone(), scope),
        )),
        None => parsed,
    }
}

/// The start of the name a regex of an interpolated list is called by
/// (`Interpreter::regexes_by_reference`).
pub(super) use crate::regex_named_lookup::LISTED_REGEX;

/// `text`, the source of a value that is no regex, under the `:i` / `:m` in
/// force around its interpolation. A `Regex` value keeps its own adverbs.
// Cost: O(n), n = the length of the text.
pub(super) fn under_case(text: String, case: InterpCallCase) -> String {
    match (case.ignore_case, case.ignore_mark) {
        (false, false) => text,
        (true, false) => format!("[:i {text}]"),
        (false, true) => format!("[:m {text}]"),
        (true, true) => format!("[:i :m {text}]"),
    }
}

impl Interpreter {
    /// The env a regex code interpolation (`<{ code }>`, `$( code )`,
    /// `@( code )`) runs over: the match-time env (`make_regex_eval_env`)
    /// with the module file-scope lexicals `code` names seeded in, and `$_`
    /// bound to the match target.
    ///
    /// A module's file-scope lexicals are resolved by the normal compiled
    /// variable reader through the module/unit lexical stores rather than by
    /// a plain env lookup, so a module routine's regex fragments are seeded
    /// explicitly. Match-local `:my`/`:let` values keep precedence. The topic
    /// is set after `make_regex_eval_env`, which installs the `:my`/`:let`
    /// lexicals, so it wins over them — unless the regex captured its
    /// defining scope's `$_` (`install_regex_closure_scope` pinned it, #9610).
    ///
    /// Cost: O(e + v), e = the env size (the copy-on-write clone is O(1), the
    /// capture bindings are O(captures)), v = the variables `code` names.
    pub(super) fn regex_code_interp_env(
        &self,
        code: &str,
        caps: &RegexCaptures,
        target: &str,
    ) -> crate::env::Env {
        let mut env = self.make_regex_eval_env(caps);
        let regex_local_names: std::collections::HashSet<String> =
            caps.regex_vars().keys().cloned().collect();
        for name in crate::opcode::CompiledCode::regex_code_interpolated_var_names(code) {
            if regex_local_names.contains(&name) {
                continue;
            }
            if let Some(value) = self.get_env_with_main_alias(&name) {
                env.insert(name, value);
            }
        }
        if self.topic_state.regex_topic_pinned == 0 {
            env.insert("_".to_string(), Value::str(target.to_string()));
        } else if let Some(topic) = self.env.get("_") {
            env.insert("_".to_string(), topic.clone());
        }
        env
    }

    /// The regex source a [`RegexAtom::CodeInterp`] atom matches as at this
    /// point of the match: `code` run on this interpreter, its result as an
    /// escaped literal (`list: false`) or as an alternation over its elements
    /// (`list: true`), under the `case` of the atom ([`under_case`]). `None` when the
    /// code throws; the error is parked in `PENDING_REGEX_ERROR` for the match
    /// entry point to re-raise. A `Regex` result comes with the scope it closed
    /// over, which its pattern is matched in ([`scoped_interpolation`]).
    ///
    /// Cost: O(n + r) plus the code's own run, n = the subject's length (the
    /// topic string), r = the result's rendered length.
    pub(super) fn regex_code_interp_pattern(
        &mut self,
        code: &str,
        list: bool,
        as_regex: bool,
        caps: &RegexCaptures,
        chars: &[char],
        case: InterpCallCase,
    ) -> Option<InterpolatedSource> {
        let target: String = chars.iter().collect();
        let env = self.regex_code_interp_env(code, caps, &target);
        // The list form reads the code's value as a list: a lazy result
        // (`.grep(...)`, `.map(...)`) whole, which a bare element walk of the
        // value would see as the empty seed. `do { }` keeps a multi-statement
        // `code` one value (`@( a; b )` would be the list of both).
        let (stmts, id) = if list {
            self.parse_regex_code_cached_with_id(&format!("(do {{ {code} }}).list"))?
        } else {
            self.parse_regex_code_cached_with_id(code)?
        };
        let value = match self.run_regex_sub_eval(env, None, |interp| {
            interp.eval_block_value_cached(&stmts, id)
        }) {
            Ok(v) => v,
            Err(e) => {
                self.park_regex_code_error(e);
                return None;
            }
        };
        let mut pattern = String::new();
        // A named regex is the regex it stands for (`$(&g)`).
        let value = if list {
            value
        } else {
            let value = self.interpolated_regex_value(value.into_deref());
            self.object_as_regex_text(value)?
        };
        // `Nil` matches nothing, not even the empty string.
        if !list && matches!(value.view(), ValueView::Nil) {
            return Some(("<!>".to_string(), None));
        }
        let mut scope = None;
        if list {
            let (alternation, regexes) = self.listed_interpolation_source(value, as_regex, case)?;
            pattern.push_str(&alternation);
            scope = regexes;
        } else if let ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) = value.view() {
            // A `Regex` value is matched as a pattern, as `<$re>` does.
            pattern.push_str(&regex_alternation_sources(&value, as_regex, case)[0]);
            scope = value.regex_closure_scope();
        } else if as_regex {
            let text = value.to_string_value();
            if !self.admits_regex_source(&text) {
                return None;
            }
            pattern.push_str(&under_case(text, case));
        } else {
            // An empty string matches the empty string (`/x $("")/` is `x`),
            // not a null pattern: spell it as the empty quoted literal.
            let text = value.to_string_value();
            if text.is_empty() {
                pattern.push_str("''");
            } else {
                pattern.push_str(&under_case(
                    crate::runtime::regex_parse_modifier::escape_regex_scalar_literal(&text),
                    case,
                ));
            }
        }
        Some((pattern, scope))
    }

    /// `value` of an interpolation, an object as the string it stands for.
    /// `None` when its `Str` dies, which the match then does.
    // Cost: O(1) besides the `Str` method.
    pub(super) fn object_as_regex_text(&mut self, value: Value) -> Option<Value> {
        if value.is_match_instance() || !matches!(value.view(), ValueView::Instance { .. }) {
            return Some(value);
        }
        // The `Str` of an object of a class derived from `Str` may be itself.
        let text = self.stringify_value(value);
        match text {
            Ok(text) => Some(Value::str(text)),
            Err(e) => {
                self.park_regex_code_error(e);
                None
            }
        }
    }

    /// [`Self::object_as_regex_text`] of each element of the list `value`.
    // Cost: O(k) tag tests for k elements, plus the `Str` calls.
    fn objects_as_regex_texts(&mut self, value: Value) -> Option<Value> {
        let is_object = |v: &Value| {
            matches!(v.deref_container().view(), ValueView::Instance { .. })
        };
        let Some(items) = value
            .as_list_items()
            .filter(|items| items.iter().any(is_object))
            .map(|items| items.to_vec())
        else {
            return Some(value);
        };
        let texts: Option<Vec<Value>> = items
            .into_iter()
            .map(|item| self.object_as_regex_text(item.into_deref()))
            .collect();
        Some(Value::array(texts?))
    }

    /// The alternation the elements of the list `value` match as, and the scope
    /// of the regexes among them. Under `as_regex` a string is regex source,
    /// which has to be free of code ([`Self::admits_regex_sources`]).
    // Cost: O(k + r), k = the elements, r = their rendered length.
    pub(super) fn listed_interpolation_source(
        &mut self,
        value: Value,
        as_regex: bool,
        case: InterpCallCase,
    ) -> Option<InterpolatedSource> {
        // `.list` of a not-yet-run `.map`/`.grep` is a List that reifies
        // as it is read (#21063): read it whole before walking it.
        if let ValueView::Seq(body) = value.view()
            && let Err(e) = self.pull_seq_body(&body)
        {
            self.park_regex_code_error(e);
            return None;
        }
        let value = self.objects_as_regex_texts(value)?;
        let (value, scope) = self.regexes_by_reference(&value);
        if as_regex && !self.admits_regex_sources(&value) {
            return None;
        }
        let alts = regex_alternation_sources(&value, as_regex, case);
        let mut pattern = String::new();
        crate::runtime::regex_parser::RegexParser::push_regex_interpolated_alternation(&mut pattern, &alts);
        Some((pattern, scope))
    }

    /// The elements of the list `value`, with each regex among them whose
    /// source does not stand for it (a named regex, a wrapped one, one that
    /// closed over a scope) replaced by the assertion `<.&name>`, and the scope
    /// that holds them under those names, if there are any.
    // Cost: O(k), k = the elements.
    pub(super) fn regexes_by_reference(
        &self,
        value: &Value,
    ) -> (Value, Option<std::sync::Arc<crate::value::ValueMap>>) {
        let mut regexes = crate::value::ValueMap::default();
        // One regex is a list of itself.
        let one = [value.clone()];
        let items: Vec<Value> = value
            .as_list_items()
            .unwrap_or(&one)
            .iter()
            .enumerate()
            .map(|(at, item)| {
                // `($r, 6)` holds the variable's container.
                let item = item.clone().into_deref().into_descalarized();
                let regex = &item.clone().without_regex_roles();
                let by_reference = match regex.view() {
                    ValueView::Routine { is_regex: true, .. } => true,
                    ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => {
                        regex.regex_closure_scope().is_some() || self.regex_value_is_wrapped(regex)
                    }
                    _ => false,
                };
                if !by_reference {
                    return item;
                }
                let name = format!("&{LISTED_REGEX}{at}");
                let reference = Value::regex(format!("<.{name}>"));
                regexes.insert(name, regex.clone());
                reference
            })
            .collect();
        let scope = (!regexes.is_empty()).then(|| std::sync::Arc::new(regexes));
        (Value::array(items), scope)
    }


    /// The pattern a [`RegexAtom::CodeInterp`] atom matches at `pos`: its code
    /// run once, where the cursor reaches it ([`Self::regex_code_interp_pattern`]),
    /// and the result parsed. `None` when the code
    /// throws (the error is parked for the match entry point) or the result
    /// does not parse. `context` carries the case flag and the active named
    /// rule package, if this interpolation runs inside a subrule frame.
    ///
    /// Cost: O(n + r) plus the code's run, n = the subject's length, r = the
    /// result's rendered length (the parse is cached by source).
    pub(in crate::runtime) fn regex_code_interp_parsed(
        &mut self,
        code: &str,
        list: bool,
        as_regex: bool,
        chars: &[char],
        current_caps: &RegexCaptures,
        context: (InterpCallCase, Option<Symbol>),
    ) -> Option<std::sync::Arc<RegexPattern>> {
        let (case, rule_pkg) = context;
        self.with_regex_rule_package_context(rule_pkg, |interp| {
            let (source, scope) = interp.regex_code_interp_pattern(
                code,
                list,
                as_regex,
                current_caps,
                chars,
                case,
            )?;
            Some(scoped_interpolation(interp.parse_regex(&source)?, scope))
        })
    }

    /// Every end of an interpolated pattern `parsed` at `pos`, lowest priority
    /// first, each with an empty capture delta: the interpolated pattern is a
    /// regex of its own, and rakudo keeps none of its captures
    /// (`"ab" ~~ / @( rx{ (\w) } ) b /` has no `$0`). Every end is
    /// computed up front; the compiled engine runs the pattern as a frame
    /// instead, resumed on demand, and comes here only for one that declines.
    ///
    /// Cost: the pattern's all-ends match at `pos`, plus O(e) for the e ends.
    pub(in crate::runtime) fn regex_code_interp_pattern_ends(
        &mut self,
        parsed: &RegexPattern,
        chars: &[char],
        pos: usize,
        pkg: Symbol,
    ) -> Vec<(usize, RegexCaptures)> {
        let mut out: Vec<(usize, RegexCaptures)> = self
            .regex_match_ends_from_caps_in_pkg(parsed, chars, pos, pkg)
            .into_iter()
            .map(|(end, _)| (end, RegexCaptures::default()))
            .collect();
        out.reverse();
        out
    }

    /// Every end of the pattern a `<{ ... }>` / `<@(...)>` atom interpolates at
    /// `pos`, for the position-only matcher.
    ///
    /// Cost: one run of the code, plus the interpolated pattern's all-ends
    /// match at `pos`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn regex_code_interp_ends_unrecorded(
        &mut self,
        code: &str,
        list: bool,
        as_regex: bool,
        chars: &[char],
        pos: usize,
        current_caps: &RegexCaptures,
        pkg: Symbol,
        case: InterpCallCase,
    ) -> Vec<(usize, RegexCaptures)> {
        let Some((source, scope)) = self.with_rule_self(code, chars, pos, pkg, |interp| {
            interp.regex_code_interp_pattern(
                code,
                list,
                as_regex,
                current_caps,
                chars,
                case,
            )
        }) else {
            return Vec::new();
        };
        let Some(parsed) = self.parse_regex(&source) else {
            return Vec::new();
        };
        let parsed = scoped_interpolation(parsed, scope);
        self.regex_code_interp_pattern_ends(&parsed, chars, pos, pkg)
    }
}

/// The alternatives an interpolated list contributes to a regex: a
/// `Regex` element as its own source, anything else as an escaped
/// literal (or, under `as_regex`, as its own text, which the assertion
/// forms `<@x>` / `<$x>` parse as regex source). A non-list value is a
/// one-element list. A source of a list is a group, so that a `||` or an
/// adverb in it stays its own. `case` holds for what is no regex.
///
/// Cost: O(k + r), k = the elements, r = their rendered length.
pub(in crate::runtime) fn regex_alternation_sources(
    value: &Value,
    as_regex: bool,
    case: InterpCallCase,
) -> Vec<String> {
    let render = |elt: &Value| match elt.view() {
        ValueView::Regex(pat) => pat.to_string(),
        ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
        _ if as_regex => under_case(elt.to_string_value(), case),
        _ => under_case(
            crate::runtime::regex_parse_modifier::escape_regex_scalar_literal(
                &elt.to_string_value(),
            ),
            case,
        ),
    };
    let listed = |elt: &Value| match elt.view() {
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => render(elt),
        // An undefined element is the empty string.
        ValueView::Nil | ValueView::Package(_) if !as_regex => "''".to_string(),
        _ if as_regex => format!("[{}]", render(elt)),
        _ => render(elt),
    };
    match value.view() {
        ValueView::Array(arr, _) => arr.iter().map(listed).collect(),
        ValueView::Seq(items) => items.iter().map(listed).collect(),
        ValueView::Slip(items) => items.iter().map(listed).collect(),
        _ => vec![render(value)],
    }
}
