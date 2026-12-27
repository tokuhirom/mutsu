//! Stream I/O builtins: `print`/`prompt`/`get`/`getc`/`lines`/`words`.
use super::*;

impl Interpreter {
    /// `lines`/`words` in *sub* form take an `IO()`-coercible positional exactly
    /// like `slurp` does, so an `IO::Path` argument must open and read the file
    /// rather than being stringified into a one-element list
    /// (raku: `lines($path)` is `$path.lines`). Delegating to
    /// `io_path_lines`/`io_path_words` — the single implementation the
    /// `.lines`/`.words` *method* rows use — keeps the two spellings in agreement
    /// instead of growing a second read+split path here.
    fn try_io_path_content_sub(
        &mut self,
        args: &[Value],
        words: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let first = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..)))?;
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = first.view()
        else {
            return None;
        };
        if !Self::is_io_path_lexical_class(class_name.as_str()) {
            return None;
        }
        let rest: Vec<Value> = args
            .iter()
            .filter(|a| !std::ptr::eq(*a, first))
            .cloned()
            .collect();
        let attributes = attributes.to_map();
        Some(if words {
            self.io_path_words(&attributes, &rest)
        } else {
            self.io_path_lines(&attributes, &rest)
        })
    }

    /// The routine form of `say`/`put`/`print`/`note` (`&say(...)`, an alias
    /// `my &s = &say`, ...): the same renderer the opcodes use.
    // Cost: as `render_output`.
    pub(super) fn builtin_print(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let kind = crate::vm::OutputKind::from_name(name)
            .ok_or_else(|| RuntimeError::new(format!("not an output routine: {name}")))?;
        self.render_output(kind, args.to_vec())?;
        Ok(self.io.take_output_handle_result().unwrap_or(Value::TRUE))
    }

    pub(super) fn builtin_prompt(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(first) = args.first() {
            let msg = self
                .call_method_with_values(first.clone(), "Str", vec![])
                .map(|v| v.to_string_value())
                .unwrap_or_else(|_| first.to_string_value());
            self.write_to_named_handle("$*OUT", &msg, false)?;
        }
        let handle = self
            .get_dynamic_handle("$*IN")
            .or_else(|| self.default_input_handle());
        if let Some(handle) = handle {
            // At end of input `prompt` returns `Nil` (like `get`), not an empty
            // string: `prompt(...).defined` is False.
            return Ok(match self.read_line_from_handle_value(&handle)? {
                // `prompt` answers `val($line)`: a numeric-looking line is an
                // allomorph (`IntStr`, `RatStr`, ...), anything else a plain Str.
                Some(line) => super::builtins_collection::builtin_val(&[Value::str(line)]),
                None => Value::NIL,
            });
        }
        Ok(Value::NIL)
    }

    /// `lines()` / `get()` are `$*ARGFILES.lines` / `$*ARGFILES.get`: when
    /// roles were mixed into the default input handle (`$*ARGFILES does R`),
    /// the mixin's override has to run, with the native method reachable
    /// through its `callsame`.
    // Cost: O(1) to decline; the method call otherwise.
    // The right shape is the compiler lowering a zero-argument `lines()` /
    // `get()` to `$*ARGFILES.lines` / `.get`; this keeps the builtin and
    // dispatches to the mixin only when roles were mixed into the handle.
    fn argfiles_mixin_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Only the default-handle forms: no positional argument (a named one,
        // `lines(:!chomp)`, is passed on to the method).
        if !args.iter().all(Value::is_string_pair_value) {
            return None;
        }
        let handle = self.default_input_handle()?;
        // Anything but a plain `IO::Handle` answers by its own method: a role
        // mixed into the handle, and `$*ARGFILES`'s `IO::ArgFiles` cat
        // (#17754), whose per-file switching the builtin's line reader lacks.
        let mixed = match handle.view() {
            ValueView::Mixin(..) => true,
            ValueView::Instance { class_name, .. } => class_name != crate::sym!("IO::Handle"),
            _ => false,
        };
        if !mixed {
            return None;
        }
        // The mixin's `callsame` reaches the native method, which reads through
        // this same function: only the outermost call dispatches to the mixin.
        thread_local! {
            static IN_ARGFILES_MIXIN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
        }
        if IN_ARGFILES_MIXIN.with(|c| c.replace(true)) {
            return None;
        }
        let result = self.call_method_with_values(handle, name, args.to_vec());
        IN_ARGFILES_MIXIN.with(|c| c.set(false));
        Some(result)
    }

    /// `lines($fh)`, `get($fh)` and so on are `$fh.lines`, `$fh.get`: a pipe
    /// and an `IO::CatHandle` read through methods of their own.
    // Cost: O(a) to decline, a = arguments; the method call otherwise.
    fn own_reader_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let at = args
            .iter()
            .position(|arg| !matches!(arg.view(), ValueView::Pair(..)))?;
        let handle = args[at].deref_container();
        let ValueView::Instance { class_name, .. } = handle.view() else {
            return None;
        };
        if class_name != crate::sym!("IO::Pipe") && class_name != crate::sym!("IO::CatHandle") {
            return None;
        }
        let mut rest = args.to_vec();
        rest.remove(at);
        Some(self.call_method_with_values(handle, name, rest))
    }

    pub(super) fn builtin_get(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(result) = self.argfiles_mixin_method("get", args) {
            return result;
        }
        if let Some(result) = self.own_reader_method("get", args) {
            return result;
        }
        let handle = args
            .first()
            .cloned()
            .or_else(|| self.default_input_handle());
        if let Some(handle) = handle {
            self.require_text_handle(&handle, "get")?;
            return Ok(self
                .read_line_from_handle_value(&handle)?
                .map(Value::str)
                .unwrap_or(Value::NIL));
        }
        Ok(Value::NIL)
    }

    pub(super) fn builtin_getc(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(result) = self.argfiles_mixin_method("getc", args) {
            return result;
        }
        if let Some(result) = self.own_reader_method("getc", args) {
            return result;
        }
        let handle = args
            .first()
            .cloned()
            .or_else(|| self.default_input_handle());
        if let Some(handle) = handle {
            self.require_text_handle(&handle, "getc")?;
            // Read one grapheme cluster (base + extending codepoints), matching
            // `.chars`/`.comb`; seekable files use the grapheme path, other
            // targets fall back to a single codepoint.
            if let Some(g) = self.read_grapheme_from_handle_value(&handle, 1)? {
                return Ok(if g.is_empty() {
                    Value::NIL
                } else {
                    Value::str(g)
                });
            }
            let s = self.read_chars_from_handle_value(&handle, Some(1))?;
            if s.is_empty() {
                return Ok(Value::NIL);
            }
            return Ok(Value::str(s));
        }
        Ok(Value::NIL)
    }

    pub(super) fn builtin_lines(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(result) = self.argfiles_mixin_method("lines", args) {
            return result;
        }
        if let Some(result) = self.own_reader_method("lines", args) {
            return result;
        }
        if let Some(result) = self.try_io_path_content_sub(args, false) {
            return result;
        }
        // Named args (`:chomp`, `:count`) may appear before or after the string
        // argument (`lines(:!chomp, "a\nb")`), so partition them out first and
        // treat the first *positional* argument as the string/handle.
        let mut chomp = true;
        let mut count_only = false;
        let mut positional: Vec<&Value> = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "chomp" => chomp = value.truthy(),
                ValueView::Pair(key, value) if key == "count" => count_only = value.truthy(),
                _ => positional.push(arg),
            }
        }
        if let Some(first) = positional.first()
            && crate::runtime::handle_io::handle_id_from_value(first).is_none()
        {
            let mut limit: Option<usize> = None;
            for arg in &positional[1..] {
                match crate::value::str_iter_limit(arg) {
                    Some(parsed) => limit = parsed,
                    // `head` reads it, as in the method.
                    None => {
                        let call: Vec<Value> = args[1..].to_vec();
                        return self.call_method_with_values((*first).clone(), "lines", call);
                    }
                }
            }
            let mode = crate::value::StrIterMode::Lines { chomp };
            // `lines(:count)` returns the number of lines instead of the list.
            if count_only {
                let n = crate::value::str_iter_count(first, mode, limit);
                return Ok(Value::int(n as i64));
            }
            // `lines` returns the same Seq as the `Str.lines` method form (so
            // `.^name` is Seq and `.head(3)` reads only a prefix).
            return Ok(crate::value::str_iter_seq(first, mode, limit));
        }

        let handle = args
            .first()
            .cloned()
            .or_else(|| self.default_input_handle());
        // A default input handle with roles mixed in (`$*ARGFILES does R`) is
        // still the open handle: read through a plain `IO::Handle` view of the
        // same cell. (Not done in `handle_id_from_value`: a mixin of `$*OUT`
        // that overrides `print` must keep seeing its own method.)
        let handle = handle.map(|h| match h.view() {
            ValueView::Mixin(inner, _) => (**inner).clone(),
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name.as_str().starts_with("IO::Handle+{") => Value::instance_sharing_cell(
                &attributes,
                crate::sym!("IO::Handle"),
                attributes.instance_id(),
            ),
            _ => h,
        });
        if let Some(handle) = handle {
            self.require_text_handle(&handle, "lines")?;
            let mut limit: Option<usize> = None;
            let mut close_after = false;
            let extra_args = if args.len() > 1 { &args[1..] } else { &[] };
            for arg in extra_args {
                match arg.view() {
                    ValueView::Pair(k, v) if k == "close" => {
                        close_after = v.truthy();
                    }
                    ValueView::Pair(..) => {}
                    ValueView::Int(i) => limit = Some(i.max(0) as usize),
                    ValueView::BigInt(bi) => {
                        use num_traits::ToPrimitive;
                        limit = Some(bi.to_usize().unwrap_or(usize::MAX));
                    }
                    ValueView::Whatever => {}
                    ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {}
                    ValueView::Num(f) if f >= 0.0 => limit = Some(f as usize),
                    ValueView::Rat(n, d) if d == 0 && n > 0 => {}
                    _ => {}
                }
            }
            if limit.is_none() {
                // No limit: return a lazy IO lines iterator so that
                // consumers (e.g. for-loop) can read on demand.
                // This allows `last` in `-ne` mode to exit without
                // waiting for stdin EOF. `:close` closes the handle once a
                // read reaches EOF (#16128).
                if close_after {
                    self.with_handle_mut(&handle, |state| {
                        state.close_on_exhaust = true;
                        Ok(())
                    })?;
                }
                return Ok(Value::lazy_io_lines(handle, false, false));
            }
            let mut lines = Vec::new();
            while limit.is_none_or(|n| lines.len() < n)
                && let Some(line) = self.read_line_from_handle_value(&handle)?
            {
                lines.push(Value::str(line));
            }
            if close_after {
                self.close_handle_value(&handle)?;
            }
            return Ok(Value::seq(lines));
        }
        Ok(Value::array(Vec::new()))
    }

    pub(super) fn builtin_words(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(result) = self.try_io_path_content_sub(args, true) {
            return result;
        }
        if let Some(result) = self.argfiles_mixin_method("words", args) {
            return result;
        }
        if let Some(result) = self.own_reader_method("words", args) {
            return result;
        }
        let handle = if args.is_empty() {
            self.default_input_handle()
        } else if args.first().and_then(crate::runtime::handle_io::handle_id_from_value).is_some() {
            args.first().cloned()
        } else {
            None
        };
        if let Some(handle) = handle {
            self.require_text_handle(&handle, "words")?;
            let mut limit: Option<usize> = None;
            let mut close_after = false;
            for arg in args.get(1..).unwrap_or(&[]) {
                match arg.view() {
                    ValueView::Pair(k, v) if k == "close" => {
                        close_after = v.truthy();
                    }
                    ValueView::Pair(..) => {}
                    ValueView::Int(i) => limit = Some(i.max(0) as usize),
                    ValueView::BigInt(bi) => {
                        use num_traits::ToPrimitive;
                        limit = Some(bi.to_usize().unwrap_or(usize::MAX));
                    }
                    ValueView::Whatever => {}
                    ValueView::Num(f) if f.is_infinite() && f.is_sign_positive() => {}
                    ValueView::Num(f) if f >= 0.0 => limit = Some(f as usize),
                    _ => {}
                }
            }
            // No limit: read eagerly like `IO::Handle.words`, except `:close`
            // (see `io_handle_words`).
            if limit.is_none() && close_after {
                self.with_handle_mut(&handle, |state| {
                    state.close_on_exhaust = true;
                    Ok(())
                })?;
                return Ok(Value::lazy_io_lines(handle, false, true));
            }
            let mut words = Vec::new();
            while limit.is_none_or(|n| words.len() < n)
                && let Some(word) = self.read_word_from_handle_value(&handle)?
            {
                words.push(Value::str(word));
            }
            if close_after {
                self.close_handle_value(&handle)?;
            }
            return Ok(Value::seq(words));
        }
        if let [text, limit] = args
            && !matches!(limit.view(), ValueView::Pair(..))
            && crate::value::str_iter_limit(limit).is_none()
        {
            return self.call_method_with_values(text.clone(), "words", vec![limit.clone()]);
        }
        // Non-handle argument: delegate to string-splitting words (native function)
        if !args.is_empty()
            && let Some(result) =
                crate::builtins::native_function(crate::sym!("words"), args)
        {
            return result;
        }
        // A limit that is code (`words($text, * - 1)`) is the method's.
        if let [text, limit] = args {
            return self.call_method_with_values(text.clone(), "words", vec![limit.clone()]);
        }
        Ok(Value::array(Vec::new()))
    }
}
