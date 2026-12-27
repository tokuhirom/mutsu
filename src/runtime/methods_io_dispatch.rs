use super::*;
use crate::value::ValueView;
use crate::value::value_buf::{buf_raw_bytes_or_empty, with_buf_elems};

impl Interpreter {
    pub(crate) fn dispatch_say(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        if let Some(written) = self.write_via_own_print(target) {
            return written;
        }
        let gist = self.render_gist_value(target)?;
        self.write_to_named_handle("$*OUT", &gist, true)?;
        // `Mu.say` is `say(self)`: its value is what `$*OUT`'s own `print`
        // answered (a sandbox's `$*OUT` returns a marker it later tests for).
        Ok(self.io.take_output_handle_result().unwrap_or(Value::TRUE))
    }

    /// `.say`, `.put` and `.note` of an object that has a `print` of its own:
    /// Rakudo calls that `print` and ends the line on `$*OUT` (for `.note`
    /// too), so the object's gist plays no part. A `Match` is the built-in
    /// class with such a `print` (its text); `None` for every other value
    /// whose class declares none.
    // Cost: O(d) to find the `print` of an object, d = MRO depth, O(1) for a
    // value of a built-in type; plus the call of it.
    fn write_via_own_print(&mut self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        if self.user_print_takes_say(target) {
            return Some((|| {
                let printed =
                    self.call_method_with_values(target.clone(), "print", Vec::new())?;
                Self::sink_failure_to_error(printed)?;
                self.end_line_for(target)
            })());
        }
        if let ValueView::Package(name) = target.view()
            && self
                .types
                .mro_readonly(name.as_str())
                .iter()
                .any(|class| class == "Match")
        {
            // `Match.print` reads the match's own text, which a type object
            // does not have.
            return Some(Err(crate::runtime::undefined_numeric::no_attributes(
                name.as_str(),
            )));
        }
        if target.is_match_instance() {
            return Some((|| {
                let text = self.render_str_value_checked(target)?;
                self.write_to_named_handle("$*OUT", &text, false)?;
                self.end_line_for(target)
            })());
        }
        None
    }

    /// Writes the line end after an object's own `print`: the object's
    /// `nl-out` when its class declares one, `$*OUT`'s otherwise.
    // Cost: O(d), d = MRO depth, plus the call of `nl-out`.
    fn end_line_for(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        if self.has_own_public_method(target, "nl-out") {
            let end = self.call_method_with_values(target.clone(), "nl-out", Vec::new())?;
            let end = self.render_str_value_checked(&end)?;
            self.write_to_named_handle("$*OUT", &end, false)?;
        } else {
            self.write_to_named_handle("$*OUT", "", true)?;
        }
        Ok(Value::TRUE)
    }

    /// Whether `method` is a line writer of a class with a `print` of its
    /// own: the object answers it, not the storage behind an `is Array`.
    // Cost: O(1) for any other method; a memoized probe otherwise.
    pub(crate) fn writes_via_class_print(&mut self, class: &str, method: &str) -> bool {
        matches!(method, "say" | "put" | "note")
            && self.has_user_method_sym(class, crate::sym!("print"))
    }

    /// Whether `target` has a user-declared `print` that stands in for
    /// `Mu.print`. A class whose `print`s are all `multi`s without a `proto`
    /// only adds candidates to `Mu.print`, and its `.say` stays `Mu`'s.
    // Cost: O(d), d = MRO depth.
    fn user_print_takes_say(&mut self, target: &Value) -> bool {
        if !self.has_own_public_method(target, "print") {
            return false;
        }
        let owner = match target.descalarize().view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return true,
        };
        let mro = self.types.mro_readonly(owner.as_str());
        // A handle writes through its own `say`.
        if mro.iter().any(|class| class == "IO::Handle") {
            return false;
        }
        // The nearest class whose `print` the object has: an ancestor's
        // `submethod` is not one.
        let candidates = {
            let registry = self.types.registry();
            mro.iter().find_map(|class| {
                registry
                    .user_method_overloads(class, "print")
                    .filter(|defs| {
                        class == owner.as_str() || !defs.iter().all(|def| def.is_submethod)
                    })
            })
        };
        match candidates {
            Some(defs) if defs.iter().all(|def| def.is_multi) => {
                self.lookup_proto_method(owner.as_str(), "print").is_some()
            }
            Some(_) => true,
            // A role's type object: its methods are in the role registry.
            None => self
                .types
                .role_declares_public_method(owner.as_str(), "print"),
        }
    }

    /// Whether the class of `target`, or a role mixed into it, declares a
    /// public method `name`.
    // Cost: O(d), d = MRO depth.
    fn has_own_public_method(&mut self, target: &Value, name: &str) -> bool {
        let target = target.descalarize();
        if target.is_mixin_value() {
            if self.types.mixin_role_has_method(target, name) {
                return true;
            }
            return matches!(target.view(), ValueView::Mixin(inner, _)
                if self.has_own_public_method(inner, name));
        }
        let owner = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => Symbol::intern_static(crate::runtime::utils::value_type_name(target)),
        };
        self.has_user_method_including_role_of(owner, Symbol::intern(name))
    }

    pub(crate) fn dispatch_print(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        let content = self.render_str_value_checked(target)?;
        self.write_to_named_handle("$*OUT", &content, false)?;
        Ok(self.io.take_output_handle_result().unwrap_or(Value::TRUE))
    }

    pub(super) fn dispatch_printf(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        // No-arg method form `$format.printf`, the `print`-ing twin of
        // `dispatch_sprintf`: the stringified invocant is the format, consumed
        // against zero arguments, so a format carrying any directive
        // (`"%s".printf`) is an arg-count mismatch exactly as `printf("%s")` is,
        // while a directive-free string (`"plain".printf`, `42.printf`) writes
        // itself and `%%` collapses to a literal `%`.
        let content = self.render_str_value_checked(target)?;
        crate::runtime::sprintf::validate_sprintf_directives(&content, 0)?;
        let formatted = crate::runtime::format_sprintf_args(&content, &[]);
        self.write_to_named_handle("$*OUT", &formatted, false)?;
        Ok(Value::TRUE)
    }

    pub(super) fn dispatch_sprintf(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        // No-arg method form: `$format.sprintf`. The stringified invocant is the
        // format, consumed against zero arguments — so a format with any directive
        // (`"%s".sprintf`) is an arg-count mismatch, exactly as `sprintf("%s")` is,
        // while a directive-free string (`"no dir".sprintf`, `42.sprintf`) renders
        // as itself.
        let content = self.render_str_value_checked(target)?;
        crate::runtime::sprintf::validate_sprintf_directives(&content, 0)?;
        // Still run the formatter so an escaped `%%` collapses to a literal `%`
        // (`"100%%".sprintf` is `100%`), matching `sprintf("100%%")`.
        Ok(Value::str(crate::runtime::format_sprintf_args(
            &content,
            &[],
        )))
    }

    pub(crate) fn dispatch_put(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        if let Some(written) = self.write_via_own_print(target) {
            return written;
        }
        // `put` is `print` plus a newline, so it must go through the same
        // string-context rendering: `render_str_value` honors a user-defined or
        // native `.Str` method, while the raw `to_string_value()` this used to
        // call only ever saw the built-in stringification. That made
        // `$obj.put` print `ClassName()` for any object with a custom `.Str`
        // (e.g. `$*RAKU.put` printed `Perl()` instead of `Raku`).
        let content = self.render_str_value_checked(target)?;
        self.write_to_named_handle("$*OUT", &content, true)?;
        Ok(self.io.take_output_handle_result().unwrap_or(Value::TRUE))
    }

    pub(crate) fn dispatch_note(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        if let Some(written) = self.write_via_own_print(target) {
            return written;
        }
        self.note_gist(target)
    }

    /// The `note(target)` routine: the gist to `$*ERR`, whatever methods the
    /// value has.
    // Cost: O(n), n = characters of the gist.
    fn note_gist(&mut self, target: &Value) -> Result<Value, RuntimeError> {
        let content = format!("{}\n", self.render_gist_value(target)?);
        self.write_to_named_handle("$*ERR", &content, false)?;
        // `note` returns True (like the `note LIST` sub form), not Nil.
        Ok(Value::TRUE)
    }

    /// `.snitch` — raku 6.e's mid-expression debugging probe (`Type/Any.rakudoc`,
    /// `method snitch(\snitchee: &snitcher = &note)`). It hands the invocant to
    /// a logger (`note` by default) and then returns it **unchanged**, so it can
    /// be spliced into the middle of a chain without disturbing it:
    /// `(1..3).Seq.snitch.map(*+2)`.
    ///
    /// `None` below language version 6.e, so the method is simply not there —
    /// rakudo reports `No such method 'snitch'` without the pragma, exactly as
    /// falling through to ordinary dispatch does here.
    // Cost: O(n + r + c), n = Seq items, r = rendered output and c = logger cost.
    pub(crate) fn dispatch_snitch(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::parser::current_language_version().starts_with("6.e") {
            return None;
        }
        // ADR-0067 slice 3a: `.snitch` declares its invocant raw
        // (`method snitch(\snitchee: ...)`), so an lvalue call hands it the
        // caller's *container* and `$a.snitch = 5` writes through it. Log the
        // contained value — a container is transparent to the logger — but
        // return the invocant EXACTLY as given, container and all, which is what
        // makes the write reach `$a`.
        let logged = match args.first() {
            None => {
                let shown = target.deref_container();
                self.note_gist(&shown)
            }
            Some(snitcher) => {
                let shown = target.deref_container();
                // Calling the snitcher with an unitemized Seq gives it a List
                // of the Seq's items. The raw invocant itself still returns
                // unchanged after the call.
                let logged_arg = match shown.view() {
                    ValueView::Seq(items) => Value::array(items.to_vec()),
                    _ => shown,
                };
                // The enclosing `.snitch(&dd)` call names `&dd` as its own
                // argument. That source name does not describe the invocant
                // passed to the logger and must not appear in dd's output.
                let saved_sources = self.dispatch.take_pending_call_arg_sources();
                let result = self.call_sub_value(snitcher.clone(), vec![logged_arg]);
                self.dispatch.set_pending_call_arg_sources(saved_sources);
                result
            }
        };
        Some(logged.map(|_| target.clone()))
    }


    // Cost: O(n + p + r), n = input bytes, p = replacement bytes, r = output bytes.
    pub(crate) fn dispatch_encode(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // A `Cool` type object boxes no string to encode: Rakudo's `encode`
        // unboxes the invocant (`Str.encode`, `IntStr.encode`).
        if let ValueView::Package(name) = target.view()
            && (self.is_enum_type_object(target)
                || Self::is_builtin_type(name.as_str())
                    && Self::type_matches("Cool", name.as_str()))
        {
            // Only `Str` has a candidate for a type object, and its encoding
            // is a `Str`.
            let encoding = super::refused_argument::positional(args, 0);
            if encoding.is_some_and(|name| !self.type_matches_value("Str", &name))
                || self.is_enum_type_object(target) || !Self::type_matches("Str", name.as_str()) {
                return Err(super::methods_signature_errors::builtin_method_no_match(
                    target, "encode", args,
                ));
            }
            return Err(RuntimeError::new(format!(
                "Cannot unbox a type object ({}) to a str.",
                crate::value::user_facing_type_name(name.as_str())
            )));
        }
        // Positional args: [0] = encoding name, [1] = Unicode normalization form
        // (`C`/`D`/`KC`/`KD` i.e. NFC/NFD/NFKC/NFKD). Rakudo `#?rakudo skip`s the
        // normalization-form parameter ("We do not handle NDF yet"); mutsu
        // applies it (roast S32-str/encode.t "encoding to UTF-8, with NFD").
        let positionals: Vec<&Value> = args.iter().filter(|v| !v.is_string_pair_value()).collect();
        let encoding = positionals
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| "utf-8".to_string());
        // `:!replacement` (an explicit `False`) must behave exactly like
        // omitting the adverb: both leave `replacement` at `None`, which
        // routes `encode_with_encoding_and_replacement` to the STRICT path
        // that throws on an unencodable codepoint. Only a truthy value opts
        // into the lenient path — `Bool(true)` falls back to the default `?`
        // replacement string, anything else is used as the literal
        // replacement text. Treating `False` like any other present value
        // (the previous `.map`, unconditional over `Option::Some`) instead
        // stringified it to `"False"` and used THAT as the replacement text,
        // so `.encode('ascii', :!replacement)` silently substituted bytes
        // from "False" for every non-ASCII codepoint instead of throwing.
        let replacement_value = crate::runtime::call_helpers::named_value(args, "replacement");
        let replacement = crate::runtime::methods_string_encoding::encoding_replacement(replacement_value.as_ref());
        let raw_input = target.to_string_value();
        let input = match positionals.get(1).map(|v| v.to_string_value()) {
            Some(nf) => normalize_for_encode(&raw_input, &nf),
            None => raw_input,
        };
        self.encode_string_buffer(&input, &encoding, replacement.as_deref())
    }

    /// `Blob.decode($encoding, :$replacement)`: the buffer as text, by the
    /// encoding named (the buffer's own default when absent: UTF-16 for a
    /// `utf16`, UTF-8 otherwise, 16-bit buffers included).
    /// `None` for a receiver that is not a `Buf`/`Blob`. The one implementation,
    /// reached only through the `Blob`/`Buf` `decode` rows
    /// (`method_table::blob_decode`).
    // Cost: O(e) to copy the elements out and decode them, e = elements.
    pub(crate) fn decode_buf(
        &self,
        target: &Value,
        encoding: Option<&Value>,
        replacement: Option<&Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
            && crate::runtime::utils::is_buf_or_blob_class(class_name.as_str())
        {
            let cn = class_name.resolve();
            // `buf_elem_width` recognizes every 16-bit spelling (`buf16`,
            // `blob16`, `Buf[uint16]`, `Blob[uint16]`, `utf16`) by checking
            // the class name for "16", unlike this previous explicit name
            // list, which missed the capitalized `Blob[uint16]` produced by
            // `blob16.new(...)` — see the matching fix + comment in
            // `builtins::decode_buf_target_bytes`.
            let is_wide = crate::value::value_buf::buf_elem_width(&cn) == 2;
            let default_encoding = crate::builtins::default_decode_encoding(&cn);
            let encoding = encoding
                .map(|v| v.to_string_value())
                .unwrap_or_else(|| default_encoding.to_string());
            let replacement = replacement.map(|v| {
                if matches!(v.view(), ValueView::Bool(true)) {
                    "\u{FFFD}".to_string()
                } else {
                    v.to_string_value()
                }
            });
            let normalized_encoding = self
                .io.find_encoding(&encoding)
                .map(|e| e.name.to_lowercase())
                .unwrap_or_else(|| encoding.to_lowercase());
            if self.io.find_encoding(&encoding).is_none()
                && crate::builtins::normalize_builtin_encoding_label(&encoding).is_none()
            {
                return Some(Err(RuntimeError::new(format!(
                    "Unknown string encoding: '{encoding}'"
                ))));
            }
            let bytes = if is_wide {
                with_buf_elems(&attributes, |items| {
                    let use_be = matches!(normalized_encoding.as_str(), "utf16be" | "utf-16be");
                    let mut out = Vec::with_capacity(items.len() * 2);
                    for item in items.iter() {
                        let unit = match item.view() {
                            ValueView::Int(i) => i as u16,
                            _ => 0u16,
                        };
                        let pair = if use_be {
                            unit.to_be_bytes()
                        } else {
                            unit.to_le_bytes()
                        };
                        out.extend_from_slice(&pair);
                    }
                    out
                })
                .unwrap_or_default()
            } else {
                buf_raw_bytes_or_empty(&attributes)
            };
            let decoded = match self.decode_with_encoding_and_replacement(
                &bytes,
                &encoding,
                replacement.as_deref(),
            ) {
                Ok(d) => d,
                Err(e) => return Some(Err(e)),
            };
            return Some(Ok(Value::str(decoded)));
        }
        None
    }

    pub(crate) fn dispatch_shape(&self, target: &Value) -> Option<Result<Value, RuntimeError>> {
        // An `Array` type object has no dimensions, as an unshaped array.
        if let ValueView::Package(name) = target.view() {
            return self
                .types
                .mro_readonly(name.as_str())
                .iter()
                .any(|base| base == "Array")
                .then(|| Ok(Value::array(vec![Value::WHATEVER])));
        }
        // A shaped hash's shape is its dimension types (#19283).
        if let ValueView::Hash(_) = target.view() {
            let dims = crate::value::shaped_hash::shaped_hash_dims(target)?;
            return Some(Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(
                    dims.iter()
                        .map(|d| Value::package(crate::symbol::Symbol::intern(d)))
                        .collect(),
                )),
                crate::value::ArrayKind::List,
            )));
        }
        if let Some(shape) = crate::value::shaped_array::jagged_array_shape(target) {
            return Some(Ok(Value::array(
                shape
                    .into_iter()
                    .map(|d| d.map_or(Value::WHATEVER, |n| Value::int(n as i64)))
                    .collect(),
            )));
        }
        if let ValueView::Array(_, kind) = target.view() {
            if kind.is_shaped()
                && let Some(shape) = crate::runtime::methods_signature_shaped::infer_array_shape(target)
            {
                return Some(Ok(Value::array(
                    shape.into_iter().map(|n| Value::int(n as i64)).collect(),
                )));
            }
            // Unshaped arrays return (*,)
            return Some(Ok(Value::array(vec![Value::WHATEVER])));
        }
        None
    }

    /// The value-carried `is default(...)` of a Hash/Array, if any. Embedded in
    /// `HashData`/`ArrayData` so it travels with the value through copy-on-write,
    /// raw-parameter binding, and list construction — unlike the name-keyed
    /// `var_default` lookup, which only resolves for a value still held under its
    /// original variable name.
    pub(crate) fn value_carried_default(target: &Value) -> Option<Value> {
        match target.view() {
            ValueView::Hash(h) => h.default.as_deref().cloned(),
            ValueView::Array(a, _) => a.default.as_deref().cloned(),
            _ => None,
        }
    }
}

/// Apply a Unicode normalization form before encoding. Accepts the short
/// names (`C`/`D`/`KC`/`KD`) and the full `NF*` names; an unrecognized value
/// is left as-is (encode as written), so a non-form second positional never
/// changes the bytes.
fn normalize_for_encode(s: &str, form: &str) -> String {
    use unicode_normalization::UnicodeNormalization;
    match form {
        "C" | "NFC" => s.nfc().collect(),
        "D" | "NFD" => s.nfd().collect(),
        "KC" | "NFKC" => s.nfkc().collect(),
        "KD" | "NFKD" => s.nfkd().collect(),
        _ => s.to_string(),
    }
}
