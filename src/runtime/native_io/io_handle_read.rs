use super::io_handle_readiness::DEFAULT_READ_ELEMS;
use super::*;

/// What Rakudo's decoder answers when a byte order mark was all there was to
/// read: the type object, not `Nil` or `""`.
// Cost: O(1).
fn str_after_bom() -> Value {
    Value::package(crate::sym!("Str"))
}

/// The answer of a `.readchars` that read `chars`.
// Cost: O(1).
fn chars_read(chars: String, after_bom: bool) -> Value {
    if chars.is_empty() && after_bom {
        str_after_bom()
    } else {
        Value::str(chars)
    }
}

impl Interpreter {
    // Cost: TODO
    pub(crate) fn io_handle_get(
        &mut self,
        target_val: &Value,
        _args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_text_handle(target_val, "get")?;
        let after_bom = self.with_handle_mut(target_val, |state| state.skip_leading_bom())?;
        Ok(match self.read_line_from_handle_value(target_val)? {
            Some(line) => Value::str(line),
            None if after_bom => str_after_bom(),
            None => Value::NIL,
        })
    }

    // Cost: TODO
    pub(crate) fn io_handle_getc(
        &mut self,
        target_val: &Value,
        _args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_text_handle(target_val, "getc")?;
        self.with_handle_mut(target_val, |state| state.skip_leading_bom())?;
        let encoding =
            self.with_handle_mut(target_val, |state| Ok(state.encoding.clone()))?;
        let needs_decode = !encoding.is_empty()
            && encoding != "utf-8"
            && encoding != "utf8"
            && encoding != "bin";
        if needs_decode {
            // For single-byte encodings, read 1 byte and decode
            let bytes = self.read_bytes_from_handle_value(target_val, 1)?;
            if bytes.is_empty() {
                Ok(Value::NIL)
            } else {
                let decoded = self.decode_with_encoding(&bytes, &encoding)?;
                Ok(Value::str(decoded))
            }
        } else {
            // UTF-8: read one grapheme cluster (base + extending
            // codepoints), matching `.chars`/`.comb`. Seekable files use
            // the grapheme path; other targets fall back to a single
            // codepoint.
            match self.read_grapheme_from_handle_value(target_val, 1)? {
                Some(s) if s.is_empty() => Ok(Value::NIL), // EOF
                Some(s) => Ok(Value::str(s)),
                None => {
                    let s = self.read_chars_from_handle_value(target_val, Some(1))?;
                    if s.is_empty() {
                        Ok(Value::NIL)
                    } else {
                        Ok(Value::str(s))
                    }
                }
            }
        }
    }

    // Cost: TODO
    pub(crate) fn io_handle_readchars(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_text_handle(target_val, "readchars")?;
        let count = if let Some(arg) = args.first() {
            match crate::runtime::handle_io::parse_out_buffer_size(arg) {
                Some(n) => Some(n),
                None => {
                    return Err(RuntimeError::new(
                        "readchars count must be a non-negative integer",
                    ));
                }
            }
        } else {
            None
        };
        let after_bom = self.with_handle_mut(target_val, |state| state.skip_leading_bom())?;
        // A bounded readchars reads that many GRAPHEMES (matching
        // `.getc`/NFG); an unbounded read (whole file) is the same string
        // either way. Non-file / non-utf8 handles fall back to codepoints.
        if let Some(n) = count
            && let Some(s) = self.read_grapheme_from_handle_value(target_val, n)?
        {
            return Ok(chars_read(s, after_bom && n > 0));
        }
        let chars = self.read_chars_from_handle_value(target_val, count)?;
        Ok(chars_read(chars, after_bom))
    }

    // Cost: TODO
    pub(crate) fn io_handle_lines(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_text_handle(target_val, "lines")?;
        let mut limit: Option<usize> = None;
        let mut close_after = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "close" => {
                    close_after = v.truthy();
                }
                // Any numeric (incl. allomorphs) is a row limit; named
                // args and Whatever/+Inf mean "no limit".
                _ => {
                    if let Some(n) = numeric_limit_arg(arg) {
                        limit = Some(n);
                    }
                }
            }
        }
        if limit.is_some() {
            // Bounded: read eagerly, return Seq
            let mut lines = Vec::new();
            while limit.is_none_or(|n| lines.len() < n)
                && let Some(line) = self.read_line_from_handle_value(target_val)?
            {
                lines.push(Value::str(line));
            }
            if close_after {
                self.close_handle_value(target_val)?;
            }
            Ok(Value::seq(lines))
        } else {
            // No limit: return a lazy IO lines iterator so that
            // consumers (e.g. for-loop) can read on demand and
            // $fh.tell reflects the current position. `:close` closes the
            // handle once a read reaches EOF (`close_on_exhaust`), so a
            // partial consumer leaves it open (#16128).
            if close_after {
                self.with_handle_mut(target_val, |state| {
                    state.close_on_exhaust = true;
                    Ok(())
                })?;
            }
            Ok(Value::lazy_io_lines(target_val.clone(), false, false))
        }
    }

    // Cost: TODO
    pub(crate) fn io_handle_words(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_text_handle(target_val, "words")?;
        let mut limit: Option<usize> = None;
        let mut close_after = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "close" => {
                    close_after = v.truthy();
                }
                // Any numeric (incl. allomorphs) is a word limit; named
                // args and Whatever/+Inf mean "no limit".
                _ => {
                    if let Some(n) = numeric_limit_arg(arg) {
                        limit = Some(n);
                    }
                }
            }
        }
        // No limit: the rest of the handle is read NOW, as Rakudo's `words`
        // consumes the whole decoder up front (`$h.words; $h.tell` is the
        // file size, `.is-lazy` is False, #16012).
        // TODO: `:close` keeps the deferred Seq, because roast
        // (S16-io/words.t) pins that a partially consumed `words(:close)`
        // leaves the handle open and only exhaustion closes it; an eager
        // read plus a close-on-exhaust hook on the Seq would also move
        // `tell` for `:close`.
        if limit.is_none() && close_after {
            self.with_handle_mut(target_val, |state| {
                state.close_on_exhaust = true;
                Ok(())
            })?;
            return Ok(Value::lazy_io_lines(target_val.clone(), false, true));
        }
        let mut words = Vec::new();
        while limit.is_none_or(|n| words.len() < n)
            && let Some(word) = self.read_word_from_handle_value(target_val)?
        {
            words.push(Value::str(word));
        }
        if close_after {
            self.close_handle_value(target_val)?;
        }
        Ok(Value::seq(words))
    }

    // Cost: TODO
    pub(crate) fn io_handle_read(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_open_handle(target_val, "read")?;
        // `Int(Cool:D) $bytes = $*DEFAULT-READ-ELEMS`.
        let count = match args.first() {
            None => DEFAULT_READ_ELEMS as i64,
            Some(arg) => match self.call_method_with_values(arg.clone(), "Int", vec![])?.view() {
                ValueView::Int(count) => count,
                _ => i64::MAX,
            },
        };
        let binary = self.with_handle_mut(target_val, |state| Ok(state.is_binary()))?;
        if count < 0 || (count == 0 && binary) {
            let source = if binary { "filehandle" } else { "decoder" };
            return Err(RuntimeError::new(format!(
                "Out of range: attempted to read {count} bytes from {source}"
            )));
        }
        let mut bytes = Vec::new();
        while (bytes.len() as i64) < count {
            // Asking for more than the file holds must not allocate it.
            let wanted = (count - bytes.len() as i64).min(DEFAULT_READ_ELEMS as i64) as usize;
            let chunk = self.read_bytes_from_handle_value(target_val, wanted)?;
            let short = chunk.len() < wanted;
            bytes.extend(chunk);
            if short {
                break;
            }
        }
        Ok(Self::make_buf(bytes))
    }

    /// `IO::Handle.READ(Int:D $bytes)`: Rakudo's primitive read, up to `$bytes`
    /// bytes from the handle as a `Buf`. Unlike `.read`, the count is required (no
    /// "read the rest" form).
    // Cost: O(b), b = bytes requested.
    pub(crate) fn io_handle_read_primitive(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_open_handle(target_val, "READ")?;
        let count = match args.first().map(Value::view) {
            Some(ValueView::Int(i)) => i.max(0) as usize,
            Some(_) => {
                let arg = &args[0];
                return Err(crate::runtime::utils::typecheck_binding_parameter_with_hint(
                    "$bytes",
                    "Int",
                    arg,
                    &crate::runtime::utils::value_short_repr(arg),
                    None,
                ));
            }
            None => {
                return Err(
                    crate::runtime::methods_signature_errors::builtin_method_no_match(
                        target_val, "READ", args,
                    ),
                );
            }
        };
        let bytes = self.read_bytes_from_handle_value(target_val, count)?;
        Ok(Self::make_buf(bytes))
    }

    // `slurp-rest` is the deprecated Rakudo spelling of "slurp the rest
    // of the handle from the current position" — same behavior as
    // `.slurp` here, which also reads from the current position.
    // Cost: TODO
    pub(crate) fn io_handle_slurp(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_open_handle(target_val, "slurp")?;
        let has_bin_arg = crate::runtime::call_helpers::named_bool(args, "bin");
        let (is_bin, handle_encoding) = self.with_handle_mut(target_val, |state| {
            let bin = has_bin_arg || state.bin || state.encoding == "bin";
            let enc = state.encoding.clone();
            Ok((bin, enc))
        })?;
        let mut all_bytes = Vec::new();
        loop {
            let chunk = self.read_bytes_from_handle_value(target_val, 8192)?;
            if chunk.is_empty() {
                break;
            }
            all_bytes.extend(chunk);
        }
        if crate::runtime::call_helpers::named_bool(args, "close") {
            self.close_handle_value(target_val)?;
        }
        if is_bin {
            return Ok(Self::make_buf(all_bytes));
        }
        self.decode_handle_text(&all_bytes, &handle_encoding).map(Value::str)
    }

    /// `bytes` read off a text handle, in its encoding. Every text-mode decode
    /// normalizes CRLF to LF, whatever the encoding (`translate_nl_in`).
    // Cost: O(n), n = bytes.
    fn decode_handle_text(&self, bytes: &[u8], encoding: &str) -> Result<String, RuntimeError> {
        let text = if matches!(encoding, "" | "utf-8" | "utf8" | "bin") {
            // The one text decoder, matching `IO::Path.slurp` and Rakudo: NFC
            // normalized, and a malformed byte throws rather than silently
            // becoming U+FFFD.
            crate::builtins::decode_utf8_handle_text(bytes)?
        } else {
            self.decode_with_encoding(bytes, encoding)?
        };
        Ok(crate::runtime::utils::translate_nl_in(text))
    }

    // Cost: TODO
    pub(crate) fn io_handle_split(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(result) = self.pipe_text_method(target_val, "split", args) {
            return result;
        }
        self.require_text_handle(target_val, "split")?;
        // Slurp the handle, optionally close it, then delegate to the
        // generic Str.split implementation.
        let close = args.iter().any(
            |a| matches!(a.view(), ValueView::Pair(k, v) if k == "close" && v.truthy()),
        );
        // Filter out :close from args before delegating to split.
        let split_args: Vec<Value> = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(k, _) if k == "close"))
            .cloned()
            .collect();
        let mut all_bytes = Vec::new();
        loop {
            let chunk = self.read_bytes_from_handle_value(target_val, 8192)?;
            if chunk.is_empty() {
                break;
            }
            all_bytes.extend(chunk);
        }
        let encoding = self.with_handle_mut(target_val, |state| Ok(state.encoding.clone()))?;
        let text = self.decode_handle_text(&all_bytes, &encoding)?;
        if close {
            let _ = self.close_handle_value(target_val)?;
        }
        self.handle_split_method(Value::str(text), split_args)
    }

    // Cost: TODO
    pub(crate) fn io_handle_comb(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if let Some(result) = self.pipe_text_method(target_val, "comb", args) {
            return result;
        }
        self.require_text_handle(target_val, "comb")?;
        // Slurp the handle, optionally close it, then delegate to the
        // generic Str.comb implementation.
        let close = args.iter().any(
            |a| matches!(a.view(), ValueView::Pair(k, v) if k == "close" && v.truthy()),
        );
        // Filter out :close from args before delegating to comb.
        let comb_args: Vec<Value> = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(k, _) if k == "close"))
            .cloned()
            .collect();
        let mut all_bytes = Vec::new();
        loop {
            let chunk = self.read_bytes_from_handle_value(target_val, 8192)?;
            if chunk.is_empty() {
                break;
            }
            all_bytes.extend(chunk);
        }
        let encoding = self.with_handle_mut(target_val, |state| Ok(state.encoding.clone()))?;
        let text = self.decode_handle_text(&all_bytes, &encoding)?;
        if close {
            let _ = self.close_handle_value(target_val)?;
        }
        self.call_method_with_values(Value::str(text), "comb", comb_args)
    }

    // Cost: TODO
    pub(crate) fn io_handle_supply(
        &mut self,
        target_val: &Value,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        self.require_open_handle(target_val, "Supply")?;
        // Extract :size named parameter (default 65536)
        let size = args
            .iter()
            .find_map(|a| {
                if let ValueView::Pair(name, val) = a.view()
                    && name == "size"
                {
                    match val.view() {
                        ValueView::Int(i) => Some(i as usize),
                        _ => None,
                    }
                } else {
                    None
                }
            })
            .unwrap_or(65536);

        let is_bin = self.with_handle_mut(target_val, |state| Ok(state.is_binary()))?;
        let mut values = Vec::new();
        if is_bin {
            // Binary mode: read bytes in chunks, produce Buf instances
            loop {
                let bytes = self.read_bytes_from_handle_value(target_val, size)?;
                if bytes.is_empty() {
                    break;
                }
                for chunk in bytes.chunks(size) {
                    values.push(crate::value::value_buf::make_buf_from_bytes(
                        crate::sym!("Buf[uint8]"),
                        chunk,
                    ));
                }
                if bytes.len() < size {
                    break;
                }
            }
        } else {
            // Text mode: the rest of the handle, in chunks of `size` chars.
            let content = self.read_chars_from_handle_value(target_val, None)?;
            values = text_portions(&content, size);
        }

        let mut supply_attrs = HashMap::new();
        supply_attrs.insert("live".to_string(), Value::FALSE);
        supply_attrs.insert("values".to_string(), Value::array(values));
        Ok(Value::make_instance(crate::sym!("Supply"), supply_attrs))
    }
}

/// `text` in pieces of `size` characters as Raku counts them, the last one
/// maybe shorter: what the `Supply` of a handle emits.
// Cost: O(n), n = length of the text.
pub(super) fn text_portions(text: &str, size: usize) -> Vec<Value> {
    use crate::grapheme_break::UnicodeSegmentation;
    let mut graphemes = text.graphemes(true);
    std::iter::from_fn(|| {
        let portion: String = graphemes.by_ref().take(size.max(1)).collect();
        (!portion.is_empty()).then(|| Value::str(portion))
    })
    .collect()
}
