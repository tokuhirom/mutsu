use super::*;
use crate::builtins::string_pos::grapheme_len;

/// What a call to `index`/`rindex` searches for and from where, once its
/// arguments are bound to one of rakudo's candidates.
struct SearchArgs {
    needles: Vec<String>,
    /// Whether the needles came from a list (the `@needles` candidates).
    listed: bool,
    pos: Option<Value>,
}

/// A method that takes a position to search from.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Search {
    Contains,
    Index,
    Indices,
    Rindex,
    SubstrEq,
}

impl Search {
    fn name(self) -> &'static str {
        match self {
            Search::Contains => "contains",
            Search::Index => "index",
            Search::Indices => "indices",
            Search::Rindex => "rindex",
            Search::SubstrEq => "substr-eq",
        }
    }

    /// The `Failure` of a position before the start or past any native int.
    // Cost: O(1).
    fn out_of_range(self, got: Value, len: usize) -> Value {
        RuntimeError::out_of_range_failure(
            &format!("Position in calling '{}'", self.name()),
            got,
            &format!("0..{len}"),
        )
    }
}

/// The dispatch failure of a call none of the candidates binds: a `Regex`
/// needle is not `Cool`, and a type object is not a position.
// Cost: O(1) for a call that binds; O(p) to describe it otherwise,
// p = positional arguments.
fn no_candidate_error(
    search: Search,
    target: &Value,
    positional: &[Value],
) -> Option<RuntimeError> {
    let undefined = |v: &Value| matches!(v.view(), ValueView::Package(_));
    let regex_needle = matches!(
        positional.first().map(Value::view),
        Some(ValueView::Regex(..) | ValueView::RegexWithAdverbs(..))
    );
    if !regex_needle && !positional.get(1).is_some_and(undefined) {
        return None;
    }
    let profile = positional
        .iter()
        .map(|v| {
            match v.view() {
                ValueView::Package(name) => format!("{name}:U"),
                _ => format!("{}:D", crate::value::type_name::value_type_name(v)),
            }
        })
        .collect::<Vec<_>>()
        .join(", ");
    Some(
        super::methods_signature_errors::make_multi_no_match_error_detailed(
            search.name(),
            crate::value::type_name::value_type_name(target),
            true,
            &profile,
            &[],
        ),
    )
}

impl Interpreter {
    /// The `$pos` argument of a search in a string of `len` characters, coerced
    /// with `.Int`: `Err` of the inner result is the `X::OutOfRange` `Failure`
    /// of a position no string has. One past the end is a position; nothing is
    /// found from there.
    // Cost: O(1), plus the coercion of a position that is no `Int`.
    pub(super) fn bind_search_position(
        &mut self,
        search: Search,
        pos: &Value,
        len: usize,
    ) -> Result<Result<usize, Value>, RuntimeError> {
        let pos = pos.deref_container();
        let int = if matches!(pos.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            pos
        } else {
            let int = self.call_method_with_values(pos, "Int", vec![])?;
            Self::sink_failure_to_error(int)?
        };
        Ok(search_position(&int).ok_or_else(|| search.out_of_range(int, len)))
    }

    /// Bind the positionals of `index`/`rindex` as rakudo's multis do. A
    /// `Str` invocant with an `Int` position (or none) has `@needles`
    /// candidates, which take anything `Positional`. Any other call reaches
    /// the `Cool` ones: they keep a `List` needle, except that `index` with a
    /// position stringifies it, and coerce the position with `.Int`.
    // Cost: O(e), e = needles, plus their stringification.
    fn bind_search_args(
        &mut self,
        search: Search,
        target: &Value,
        positional: &[Value],
    ) -> Result<SearchArgs, RuntimeError> {
        let needle = positional.first().map(Value::deref_container);
        let pos = positional.get(1).map(Value::deref_container);
        let int_pos = match &pos {
            Some(pos) => {
                matches!(pos.view(), ValueView::Int(_)) || self.type_matches_value("Int", pos)
            }
            None => true,
        };
        let str_candidate =
            int_pos && (target.as_str().is_some() || self.type_matches_value("Str", target));
        let listed = match &needle {
            None => false,
            Some(needle) if needle.as_str().is_some() => false,
            Some(needle) if str_candidate => {
                self.type_matches_value("Positional", needle)
                    || self.type_matches_value("PositionalBindFailover", needle)
            }
            Some(needle) => {
                (pos.is_none() || search == Search::Rindex)
                    && self.type_matches_value("List", needle)
            }
        };
        let needles = match needle {
            None => vec![String::new()],
            Some(needle) if listed => {
                // `@needles` binds a `Seq` through its `.cache`, which stays
                // readable for the caller.
                let list = if self.type_matches_value("Positional", &needle) {
                    needle
                } else {
                    self.call_method_with_values(needle, "cache", vec![])?
                };
                crate::runtime::utils::value_to_list_for_receiver(&list)
                    .iter()
                    .map(|v| self.search_needle_str(v))
                    .collect::<Result<_, _>>()?
            }
            Some(needle) => vec![self.search_needle_str(&needle)?],
        };
        let pos = match pos {
            // An allomorph (`<2>`) is an `Int` that still has to be unwrapped.
            Some(pos) if !int_pos || pos.is_mixin_value() => {
                let pos = self.call_method_with_values(pos, "Int", vec![])?;
                Some(Self::sink_failure_to_error(pos)?)
            }
            pos => pos,
        };
        Ok(SearchArgs {
            needles,
            listed,
            pos,
        })
    }

    /// The text of one needle: its `.Str`.
    // Cost: O(m), m = chars of the needle, plus a user `Str` method.
    fn search_needle_str(&mut self, needle: &Value) -> Result<String, RuntimeError> {
        if let Some(s) = needle.as_str() {
            return Ok(s.to_string());
        }
        if matches!(needle.view(), ValueView::Instance { .. }) {
            let text = self.call_method_with_values(needle.clone(), "Str", vec![])?;
            return Ok(text.to_string_value());
        }
        Ok(needle.to_string_value())
    }

    // Cost: O(c * (d + m)) amortized, d = chars from `$pos` to the match,
    // m = chars of a needle, c = needles, once the invocant's grapheme index is
    // cached (`$pos` and the hit are converted through it).
    pub(crate) fn dispatch_index(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Type objects (Package) as needle are not allowed
        if let Some(ValueView::Package(type_name)) = args.first().map(Value::view) {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller index({}:U)",
                type_name
            )));
        }
        let mut positional: Vec<Value> = Vec::new();
        let mut ignore_case = false;
        let mut ignore_mark = false;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "i" | "ignorecase" => ignore_case = value.truthy(),
                    "m" | "ignoremark" => ignore_mark = value.truthy(),
                    _ => {}
                }
            } else {
                positional.push(arg.clone());
            }
        }
        if let Some(err) = no_candidate_error(Search::Index, &target, &positional) {
            return Err(err);
        }
        let SearchArgs {
            needles,
            listed,
            pos,
        } = self.bind_search_args(Search::Index, &target, &positional)?;
        // The `(@needles, Int:D $pos)` candidate names no adverb, so it
        // ignores the ones it is passed.
        let fold = if listed && pos.is_some() {
            crate::builtins::str_prim::Fold::new(false, false)
        } else {
            crate::builtins::str_prim::Fold::new(ignore_case, ignore_mark)
        };
        // Positions go through the cached grapheme index: the search starts at
        // `start`'s byte offset instead of re-collecting the suffix (#9140).
        let (text, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let start = match pos {
            None => 0,
            Some(pos) => match search_position(&pos) {
                Some(start) => start,
                None => return Ok(Search::Index.out_of_range(pos, idx.len())),
            },
        };
        let best = needles
            .iter()
            .filter_map(|needle| {
                crate::builtins::str_prim::index(&text, &idx, start, needle, fold)
            })
            .min();
        Ok(best.map_or(Value::NIL, |at| Value::int(at as i64)))
    }

    /// Str.indices(needle, pos?, :overlap, :i, :ignorecase, :m, :ignoremark)
    // Cost: O(n + r) amortized, n = chars of the invocant, r = matches: each
    // search resumes at a byte offset from the cached grapheme index.
    pub(crate) fn dispatch_indices(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(ValueView::Package(type_name)) = args.first().map(Value::view) {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller indices({}:U)",
                type_name
            )));
        }
        let mut positional: Vec<Value> = Vec::new();
        let mut ignore_case = false;
        let mut ignore_mark = false;
        let mut overlap = false;
        for arg in args {
            if let ValueView::Pair(key, value) = arg.view() {
                match key.as_str() {
                    "i" | "ignorecase" => ignore_case = value.truthy(),
                    "m" | "ignoremark" => ignore_mark = value.truthy(),
                    "overlap" => overlap = value.truthy(),
                    _ => {}
                }
            } else {
                positional.push(arg.clone());
            }
        }
        if let Some(err) = no_candidate_error(Search::Indices, &target, &positional) {
            return Err(err);
        }
        let needle = positional
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let (text, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let start = match positional.get(1) {
            None => 0,
            Some(pos) => match self.bind_search_position(Search::Indices, pos, idx.len())? {
                Ok(start) => start,
                Err(failure) => return Ok(failure),
            },
        };
        let mut results: Vec<Value> = Vec::new();
        if needle.is_empty() {
            for i in start..=idx.len() {
                results.push(Value::int(i as i64));
            }
        } else {
            let needle_len = grapheme_len(&needle);
            let mut pos = start;
            // Each search resumes at `pos`'s byte offset, so one call is
            // O(n + hits) rather than re-concatenating the suffix per hit.
            let fold = crate::builtins::str_prim::Fold::new(ignore_case, ignore_mark);
            while pos <= idx.len() {
                let found = crate::builtins::str_prim::index(&text, &idx, pos, &needle, fold);
                match found {
                    Some(absolute_pos) => {
                        results.push(Value::int(absolute_pos as i64));
                        if overlap {
                            pos = absolute_pos + 1;
                        } else {
                            pos = absolute_pos + needle_len;
                        }
                    }
                    None => break,
                }
            }
        }
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(results)),
            crate::value::ArrayKind::List,
        ))
    }

    // Cost: O((pos - p) * m) amortized per needle, p = match position,
    // m = chars of the needle: a byte-level reverse search from `$pos`,
    // converted through the cached grapheme index.
    pub(crate) fn dispatch_rindex(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(ValueView::Package(type_name)) = args.first().map(Value::view) {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller rindex({}:U)",
                type_name
            )));
        }
        let positional: Vec<Value> = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .cloned()
            .collect();
        if let Some(err) = no_candidate_error(Search::Rindex, &target, &positional) {
            return Err(err);
        }
        let SearchArgs { needles, pos, .. } =
            self.bind_search_args(Search::Rindex, &target, &positional)?;
        let (text, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let start = match pos {
            None => None,
            Some(pos) => match search_position(&pos) {
                Some(start) => Some(start),
                None => return Ok(Search::Rindex.out_of_range(pos, idx.len())),
            },
        };
        let mut best = None;
        for needle in &needles {
            let at = crate::builtins::str_prim::rindex_from(&text, &idx, start, needle)?;
            best = best.max(at);
        }
        Ok(best.map_or(Value::NIL, |at| Value::int(at as i64)))
    }

    pub(super) fn out_of_range_error(&self, got: Value) -> RuntimeError {
        let mut attrs = HashMap::new();
        attrs.insert("got".to_string(), got);
        attrs.insert("message".to_string(), Value::str_from("X::OutOfRange"));
        let ex = Value::make_instance(crate::sym!("X::OutOfRange"), attrs);
        let mut err = RuntimeError::new("X::OutOfRange".to_string());
        err.exception = Some(Box::new(ex));
        err
    }

}

/// An `Int` position as a search start; `None` for a negative one or one too
/// big for a native int, which rakudo fails with `X::OutOfRange`. (Its small
/// ints are 32 bits wide, and its `nqp::isbig_I` answers for the rest.)
// Cost: O(1).
fn search_position(pos: &Value) -> Option<usize> {
    match pos.view() {
        ValueView::Int(i) => i32::try_from(i).ok(),
        ValueView::Bool(b) => Some(i32::from(b)),
        _ => i32::try_from(pos.as_int()?).ok(),
    }
    .and_then(|i| usize::try_from(i).ok())
}

