use super::methods_string_index::Search;
use super::*;

impl Interpreter {
    // Cost: O(d * m) amortized, d = chars searched from `$pos`, m = chars of
    // the needle, once the invocant's grapheme index is cached (`$pos` is
    // resolved through it; the suffix is borrowed). :i/:m fold the suffix,
    // O(d + m) extra.
    pub(crate) fn dispatch_contains(
        &mut self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // A type-object needle binds no candidate.
        if matches!(args.first().map(Value::view), Some(ValueView::Package(_))) {
            return Err(super::methods_signature_errors::builtin_method_no_match(
                &target, "contains", args,
            ));
        }
        if let Some(done) = self.method_through_regex_wrappers(&target, "contains", args, 0) {
            return done;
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
        let needle = self.regex_routine_as_regex_value(
            positional
                .first()
                .cloned()
                .unwrap_or(Value::str(String::new())),
        );
        // `start` is a grapheme index, resolved through the cached index (#9140).
        let (text, idx) = crate::builtins::grapheme_index::str_and_index(&target);
        let start = match positional.get(1) {
            None => 0,
            // Only `substr` and its kin count from the end.
            Some(pos) if matches!(pos.view(), ValueView::Sub(_)) => {
                return Err(super::methods_signature_errors::builtin_method_no_match(
                    &target,
                    "contains",
                    &positional,
                ));
            }
            Some(pos) => {
                match self.bind_search_position(Search::Contains, pos, idx.len())? {
                    Ok(start) if start > idx.len() => return Ok(Value::FALSE),
                    Ok(start) => start,
                    Err(failure) => return Ok(failure),
                }
            }
        };
        // Cost (Regex needle): O(1) setup for a `Str` invocant matched recently
        // (its MatchTarget is cached per payload), O(n) the first time, n =
        // chars of the invocant; plus O(start) to map `$pos`, plus the search.
        // A Regex needle means "does the pattern match anywhere from `start`?"
        // (`"abc".contains(/b/)`), not a literal search for the regex's gist.
        // It matches against the WHOLE subject from `$pos` (`:c($pos)`), not a
        // copied suffix, so a lookbehind or `<<` sees what precedes `$pos` and
        // `^` stays anchored at the start of the string.
        if let ValueView::Regex(..) | ValueView::RegexWithAdverbs(..) = needle.view() {
            let from = idx.byte_at(&text, start);
            let target = crate::runtime::MatchTarget::of_subject(&text);
            let min_pos = text[..from].chars().count();
            let found = self
                .regex_find_first_from_with_all_captures_in_value(&needle, &target, min_pos)
                .is_some();
            return crate::runtime::runtime_init::surface_regex_error(Ok(Value::truth(found)));
        }
        Ok(crate::builtins::str_prim::contains(
            &text,
            &idx,
            start,
            &needle,
            crate::builtins::str_prim::Fold::new(ignore_case, ignore_mark),
        ))
    }

    pub(crate) fn dispatch_starts_with(
        &self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.dispatch_prefix_suffix_check(target, args, true)
    }

    pub(crate) fn dispatch_ends_with(
        &self,
        target: Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.dispatch_prefix_suffix_check(target, args, false)
    }

    // Cost: O(m) amortized, m = chars of the needle (`str_prim::affix_matches`).
    pub(super) fn dispatch_prefix_suffix_check(
        &self,
        target: Value,
        args: &[Value],
        is_prefix: bool,
    ) -> Result<Value, RuntimeError> {
        let method_name = if is_prefix {
            "starts-with"
        } else {
            "ends-with"
        };
        // A `Regex` is no `Cool`: no candidate takes it.
        if args.iter().any(|arg| {
            matches!(
                arg.view(),
                ValueView::Regex(..) | ValueView::RegexWithAdverbs(..)
            )
        }) {
            return Err(crate::runtime::methods_signature_errors::builtin_method_no_match(
                &target,
                method_name,
                args,
            ));
        }
        // Separate positional and named args first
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
        // Type objects (Package) as needle should throw
        if let Some(ValueView::Package(type_name)) = positional.first().map(Value::view) {
            return Err(RuntimeError::new(format!(
                "Cannot resolve caller {}({}:U)",
                method_name, type_name
            )));
        }
        // A regex is no `Cool`, and no candidate takes one.
        if positional.first().is_some_and(Self::is_regex_like_value) {
            return Err(super::methods_signature_errors::builtin_method_no_match(
                &target,
                method_name,
                args,
            ));
        }
        let needle = positional
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        Ok(Value::truth(crate::builtins::str_prim::affix_matches(
            &target,
            &needle,
            is_prefix,
            crate::builtins::str_prim::Fold::new(ignore_case, ignore_mark),
        )))
    }
}
