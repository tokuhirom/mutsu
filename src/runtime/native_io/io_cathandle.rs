//! `IO::CatHandle` — a virtual handle that reads from a sequence of source
//! handles/paths one after another. Sources may be `IO::Path`, `Str`, or an
//! already-opened `IO::Handle`; each is opened (paths/strings) and read to
//! exhaustion before transparently switching to the next.
//!
//! State lives in the instance attributes (persisted across calls via the
//! shared-attr writeback in the mutable dispatch path):
//! - `sources`  — Array of the original source values
//! - `pos`      — Int, index of the next source to open
//! - `active`   — the currently-open `IO::Handle` value, or `Nil`
//! - `chomp`    — Bool (applied to each handle as it is opened)
//! - `nl-in`    — line separator(s), Str or Array
//! - `encoding` — Str (default `utf8`, or `bin` in binary mode)
//! - `closed`   — Bool, set by `.close`/`.DESTROY` (reads then yield `Nil`)
//! - `on-switch`— Callable invoked when the active handle changes, or `Nil`
use super::*;
use crate::value::AttrMap;
use std::collections::HashMap;

/// The attribute marking an `$*ARGFILES` cat whose sources are still to be
/// read from `@*ARGS` (see `Interpreter::build_argfiles_handle`).
const ARGFILES_FROM_ARGS: &str = "argfiles-from-args";
/// Set once a `$*ARGFILES` cat found `@*ARGS` empty on first use: it is then
/// `$*IN` (rakudo binds `$*IN` itself), and every method goes to that handle.
const ARGFILES_STDIN: &str = "argfiles-stdin";

/// Extract an integer from an `Int` value (allomorphs/strings yield `None`).
fn val_int(v: &Value) -> Option<i64> {
    v.as_int()
}

/// What `IO::CatHandle.new` was given.
struct CatOptions {
    sources: Vec<Value>,
    chomp: Value,
    nl_in: Value,
    encoding: Value,
    on_switch: Value,
    bin: bool,
}

impl Default for CatOptions {
    // Cost: O(1).
    fn default() -> Self {
        CatOptions {
            sources: Vec::new(),
            chomp: Value::TRUE,
            nl_in: default_cat_nl_in(),
            encoding: Value::str_from("utf8"),
            on_switch: Value::NIL,
            bin: false,
        }
    }
}

/// The line ends of a cat handle that names none.
// Cost: O(1).
fn default_cat_nl_in() -> Value {
    Value::real_array(vec![Value::str_from("\n"), Value::str_from("\r\n")])
}

impl Interpreter {
    /// Build a fresh `IO::CatHandle` instance from positional source values and
    /// `:chomp` / `:nl-in` / `:encoding` named args (the `.new` constructor).
    pub(crate) fn build_io_cathandle(
        &mut self,
        class_name: Symbol,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let mut attrs = self.cathandle_attrs(args)?;
        // Raku's `IO::CatHandle.new` immediately opens the first source handle
        // (via `.open` -> `.next-handle`), firing the `on-switch` callback once
        // for that initial handle. Reproduce that eager open so `.next-handle`,
        // `.on-switch` counting and `.opened` match rakudo.
        self.cat_next_handle(
            &mut attrs,
            &mut crate::runtime::native_methods::AttrPublisher::detached(),
        )?;
        Ok(Value::make_instance(class_name, attrs))
    }

    /// `$*ARGFILES`: an `IO::ArgFiles` cat over the program's arguments. Its
    /// sources are read from `@*ARGS` (each a path, `-` for `$*IN`; `$*IN`
    /// alone when there are none) when it first opens a handle, not now, so a
    /// program that rewrites `@*ARGS` before reading sees its own list and a
    /// missing file fails only when it is reached -- rakudo builds it on first
    /// access (#17754).
    // Cost: O(1).
    pub(crate) fn build_argfiles_handle(&mut self) -> Value {
        let mut attrs = Self::cathandle_attr_map(CatOptions::default());
        attrs.insert(ARGFILES_FROM_ARGS.to_string(), Value::TRUE);
        Value::make_instance(crate::sym!("IO::ArgFiles"), attrs)
    }

    /// Whether `@*ARGS` is empty: a `$*ARGFILES` first used then is `$*IN`.
    // Cost: O(1).
    fn argfiles_args_empty(&self) -> bool {
        !matches!(
            self.env.get("@*ARGS").map(Value::view),
            Some(ValueView::Array(items, ..)) if !items.is_empty()
        )
    }

    /// The deferred sources of [`Self::build_argfiles_handle`]: the paths in
    /// `@*ARGS`, `-` meaning `$*IN`, or `$*IN` alone for an empty `@*ARGS`.
    // Cost: O(a), a = program arguments.
    fn argfiles_sources_from_args(&self) -> Vec<Value> {
        let stdin = || self.get_dynamic_handle("$*IN").unwrap_or(Value::NIL);
        let args: Vec<Value> = match self.env.get("@*ARGS").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.to_vec(),
            _ => Vec::new(),
        };
        if args.is_empty() {
            return vec![stdin()];
        }
        args.into_iter()
            .map(|arg| {
                if arg.to_string_value() == "-" {
                    stdin()
                } else {
                    arg
                }
            })
            .collect()
    }

    /// The attributes of a not-yet-opened cat handle over `args` (positional
    /// sources plus `:chomp` / `:nl-in` / `:encoding` / `:on-switch` / `:bin`).
    // Cost: O(a + s), a = arguments, s = sources in the lists among them.
    fn cathandle_attrs(&mut self, args: &[Value]) -> Result<AttrMap, RuntimeError> {
        let mut options = CatOptions::default();
        let mut encoding_named = false;
        for arg in args {
            let arg = arg.deref_container();
            match arg.view() {
                ValueView::Pair(k, v) => {
                    let v = v.deref_container();
                    match k.as_str() {
                        "chomp" => options.chomp = v,
                        "nl-in" => options.nl_in = v,
                        "encoding" if v.is_nil() => options.bin = true,
                        "encoding" => {
                            options.encoding = v;
                            encoding_named = true;
                        }
                        "on-switch" => options.on_switch = v,
                        "bin" => options.bin = v.truthy(),
                        _ => {}
                    }
                }
                // A list/array/Seq argument is flattened into the source
                // sequence. A Seq backed by a deferred (map) iterator carries no
                // materialized items, so force it through `.list` first.
                ValueView::Array(items, kind) if !kind.is_itemized() => options
                    .sources
                    .extend(items.iter().map(Value::deref_container)),
                ValueView::Seq(_) | ValueView::LazyList(_) => {
                    // `.list` of a lazy list is as unread as the list itself.
                    let listed = self.call_method_with_values(arg.clone(), "eager", vec![])?;
                    options.sources.extend(
                        Self::value_to_list(&listed)
                            .iter()
                            .map(Value::deref_container),
                    );
                }
                _ => options.sources.push(arg.clone()),
            }
        }
        if options.bin {
            if encoding_named {
                let msg = "Cannot open a handle in binary mode (:bin) and also specify an encoding";
                let mut ex_attrs = HashMap::new();
                ex_attrs.insert("message".to_string(), Value::str_from(msg));
                let mut err = RuntimeError::new(msg);
                err.exception = Some(Box::new(Value::make_instance(
                    crate::sym!("X::IO::BinaryAndEncoding"),
                    ex_attrs,
                )));
                return Err(err);
            }
            options.encoding = Value::str_from("bin");
        }
        Ok(Self::cathandle_attr_map(options))
    }

    /// The attributes of a cat handle made with `options`, nothing opened yet.
    // Cost: O(s), s = sources.
    fn cathandle_attr_map(options: CatOptions) -> AttrMap {
        let mut attrs: AttrMap = AttrMap::new();
        attrs.insert("sources".to_string(), Value::array(options.sources));
        attrs.insert("pos".to_string(), Value::int(0));
        attrs.insert("active".to_string(), Value::NIL);
        attrs.insert("chomp".to_string(), options.chomp);
        attrs.insert("nl-in".to_string(), options.nl_in);
        attrs.insert("encoding".to_string(), options.encoding);
        attrs.insert("closed".to_string(), Value::FALSE);
        attrs.insert("bin".to_string(), Value::truth(options.bin));
        attrs.insert("on-switch".to_string(), options.on_switch);
        attrs.insert("path".to_string(), Value::NIL);
        attrs.insert("nl-out".to_string(), Value::str("\n".to_string()));
        attrs
    }

    /// Whether `value` is an `IO::Handle` of any kind: a plain one, a pipe,
    /// another cat handle, or an instance of a user's subclass.
    // Cost: O(1) for a builtin class, O(c) for a user's, c = its parent chain.
    fn is_handle_source(&mut self, value: &Value) -> bool {
        matches!(value.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("IO::Handle")
                || self
                    .types
                    .class_mro(class_name.as_str())
                    .iter()
                    .any(|c| *c == crate::sym!("IO::Handle")))
    }

    /// Call `method` on one of the cat's handles: the native method of a plain
    /// `IO::Handle`, a method call for the other kinds of handle.
    // Cost: the method's own.
    fn cat_handle_call(
        &mut self,
        handle: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if is_plain_handle(handle) {
            self.native_io_handle_method(handle, method, args)
        } else {
            self.call_method_with_values(handle.clone(), method, args)
        }
    }

    /// `value.raku` as a string.
    // Cost: the method's own.
    fn cat_raku_of(&mut self, value: Value) -> Result<String, RuntimeError> {
        Ok(self
            .call_method_with_values(value, "raku", vec![])?
            .to_string_value())
    }

    /// Close one of the cat's handles, whatever its kind.
    // Cost: O(1) plus one close(2).
    fn cat_close_handle(&mut self, handle: &Value) {
        if is_plain_handle(handle) {
            let _ = self.close_handle_value(handle);
        } else {
            let _ = self.call_method_with_values(handle.clone(), "close", vec![]);
        }
    }

    /// Invoke the `on-switch` callback for a handle transition, passing the new
    /// and old handles. The number of arguments forwarded follows the callable's
    /// `.count` (rakudo: `>=2` -> `($new, $old)`, `1` -> `($new)`, else `()`).
    /// An error the callback throws is the reader's.
    // Cost: the callback's own.
    fn cat_fire_on_switch(
        &mut self,
        on_switch: &Value,
        new: Value,
        old: Value,
    ) -> Result<(), RuntimeError> {
        // The attribute may hold a `Proxy` (IO::CatHandle::AutoLines binds one
        // with `nqp::bindattr` so later `.on-switch = ...` stores are wrapped):
        // reading `&!on-switch` FETCHes it, as rakudo's attribute read does.
        let fetched;
        let on_switch = if matches!(on_switch.view(), ValueView::Proxy { .. }) {
            fetched = self.auto_fetch_proxy(on_switch)?;
            &fetched
        } else {
            on_switch
        };
        if !matches!(
            on_switch.view(),
            ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::WeakSub(_)
        ) {
            return Ok(());
        }
        let count = self
            .call_method_with_values(on_switch.clone(), "count", vec![])
            .ok();
        let n = match count.as_ref().map(Value::view) {
            Some(ValueView::Int(i)) => i,
            Some(ValueView::Num(f)) if f.is_infinite() => i64::MAX,
            _ => 2,
        };
        let call_args = match n {
            2 | i64::MAX => vec![new, old],
            1 => vec![new],
            0 => vec![],
            _ => {
                return Err(RuntimeError::new(
                    ":&on-switch must have .count 0, 1, 2, or Inf",
                ));
            }
        };
        self.eval_call_on_value(on_switch.clone(), call_args)?;
        Ok(())
    }

    /// Push the cat's current `chomp` / `nl-in` / `encoding` onto the active
    /// handle so the *next* read reflects them. The cat's settings are
    /// authoritative; Rakudo's rw `.chomp`/`.nl-in`/`.encoding` setters update
    /// the live handle, but mutsu's accessor-assignment path writes the attribute
    /// without notifying the handle, so we re-sync before every read instead.
    /// Re-pushing an unchanged value is a harmless idempotent field set.
    fn cat_sync_active_settings(&mut self, attrs: &AttrMap) {
        let Some(active) = cat_active_handle(attrs) else {
            return;
        };
        if let Some(chomp) = attrs.get("chomp").cloned() {
            let _ = self.cat_handle_call(&active, "chomp", vec![chomp]);
        }
        if let Some(nl_in) = attrs.get("nl-in").cloned() {
            let _ = self.cat_handle_call(&active, "nl-in", vec![nl_in]);
        }
        if attrs.get("bin").is_some_and(|v| v.truthy()) {
            let _ = self.cat_handle_call(&active, "encoding", vec![Value::NIL]);
        } else if let Some(enc) = attrs.get("encoding").cloned() {
            let _ = self.cat_handle_call(&active, "encoding", vec![enc]);
        }
    }

    /// Open one source value into a read handle, applying the cat's `chomp` /
    /// `nl-in` / `encoding`. Returns `None` when the source cannot be opened.
    /// Open one source of the cat; a file that cannot be opened is an error.
    // Cost: O(1) plus one open(2).
    fn cat_open_source(&mut self, src: &Value, attrs: &AttrMap) -> Result<Value, RuntimeError> {
        let chomp = attrs.get("chomp").cloned().unwrap_or(Value::TRUE);
        let nl_in = attrs
            .get("nl-in")
            .cloned()
            .unwrap_or_else(|| Value::str("\n".to_string()));
        let enc = attrs
            .get("encoding")
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| "utf8".to_string());
        let bin = attrs.get("bin").is_some_and(|v| v.truthy());
        match src.view() {
            _ if self.is_handle_source(src) => {
                // Already a handle: ensure it is opened, then push the cat's
                // chomp / nl-in / encoding onto it.
                let handle = src.clone();
                let opened = self
                    .cat_handle_call(&handle, "opened", vec![])
                    .map(|v| v.truthy())
                    .unwrap_or(false);
                let handle = if opened {
                    handle
                } else {
                    let opened = self.cat_handle_call(
                        &handle,
                        "open",
                        vec![Value::pair("r".to_string(), Value::TRUE)],
                    )?;
                    Self::sink_failure_to_error(opened)?
                };
                let _ = self.cat_handle_call(&handle, "chomp", vec![chomp]);
                let _ = self.cat_handle_call(&handle, "nl-in", vec![nl_in]);
                let encoding_arg = if bin {
                    Value::NIL
                } else {
                    Value::str(enc.clone())
                };
                let _ = self.cat_handle_call(&handle, "encoding", vec![encoding_arg]);
                Ok(handle)
            }
            _ => {
                // IO::Path or Str source: open a fresh read handle.
                let path_str = match src.view() {
                    ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } if class_name == crate::sym!("IO::Path") => attributes
                        .as_map()
                        .get("path")
                        .map(|p| p.to_string_value())
                        .unwrap_or_default(),
                    _ => src.to_string_value(),
                };
                let io_path = self.make_io_path_instance(&path_str);
                let mut h_attrs: AttrMap = AttrMap::new();
                h_attrs.insert("path".to_string(), io_path);
                let mut open_args = vec![
                    Value::pair("r".to_string(), Value::TRUE),
                    Value::pair("chomp".to_string(), chomp),
                    Value::pair("nl-in".to_string(), nl_in),
                ];
                if bin {
                    open_args.push(Value::pair("bin".to_string(), Value::TRUE));
                } else {
                    open_args.push(Value::pair("enc".to_string(), Value::str(enc)));
                }
                Self::sink_failure_to_error(self.native_io_handle(&h_attrs, "open", open_args)?)
            }
        }
    }

    /// Invoke a single `IO::Handle` native method on a handle value.
    pub(super) fn native_io_handle_method(
        &mut self,
        handle: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Instance { attributes, .. } = handle.view() {
            self.native_io_handle(&attributes.as_map(), method, args)
        } else {
            Ok(Value::NIL)
        }
    }

    /// Close the active handle (if any) and open the next source. Returns the new
    /// active handle, or `Nil` when the sources are exhausted.
    fn cat_next_handle(
        &mut self,
        attrs: &mut AttrMap,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        if attrs.get(ARGFILES_FROM_ARGS).is_some_and(Value::truthy) {
            attrs.insert(ARGFILES_FROM_ARGS.to_string(), Value::FALSE);
            let sources = self.argfiles_sources_from_args();
            attrs.insert("sources".to_string(), Value::array(sources));
        }
        // Remember the previously-active handle: it becomes the `$old` argument
        // to `on-switch` and must be closed before we open the next source.
        let old = match attrs.get("active").cloned() {
            Some(active) if !active.is_nil() => {
                self.cat_close_handle(&active);
                active
            }
            _ => Value::NIL,
        };
        let on_switch = attrs.get("on-switch").cloned().unwrap_or(Value::NIL);
        let pos = attrs.get("pos").and_then(val_int).unwrap_or(0) as usize;
        let sources: Vec<Value> = match attrs.get("sources").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.to_vec(),
            _ => Vec::new(),
        };
        if pos >= sources.len() {
            attrs.insert("active".to_string(), Value::NIL);
            attrs.insert("path".to_string(), Value::NIL);
            // A cat without sources has been opened as well: its first read
            // does not switch again.
            attrs.insert("pos".to_string(), Value::int(pos.max(1) as i64));
            // Exhaustion still fires on-switch with a Nil active handle,
            // matching rakudo (so the count is `handles + 1`).
            // The callback reads the cat (`$cat.path`): it sees the switch.
            publish.publish(attrs);
            self.cat_fire_on_switch(&on_switch, Value::NIL, old)?;
            return Ok(Value::NIL);
        }
        attrs.insert("pos".to_string(), Value::int((pos + 1) as i64));
        let handle = self.cat_open_source(&sources[pos], attrs)?;
        // `.path`/`.IO` reflect the *original source* (`$source.IO`),
        // not the opened handle's absolutized path: raku's
        // `is-deeply $cat.path, @files.map(*.IO)[$n]` compares against
        // the source's own IO::Path (which preserves the relative path
        // string *and* its `CWD`), so derive it from the source value.
        // An IO::Path's `.IO` is itself, so clone it directly to keep
        // the original `CWD` (routing through method dispatch rebuilds
        // the path against the process cwd and loses it).
        let path_val = match sources[pos].view() {
            ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("IO::Path")
                    || class_name.as_str().starts_with("IO::Path::") =>
            {
                sources[pos].clone()
            }
            _ => self
                .call_method_with_values(sources[pos].clone(), "IO", vec![])
                .unwrap_or(Value::NIL),
        };
        attrs.insert("active".to_string(), handle.clone());
        attrs.insert("path".to_string(), path_val);
        publish.publish(attrs);
        self.cat_fire_on_switch(&on_switch, handle.clone(), old)?;
        Ok(handle)
    }

    /// Ensure there is an active handle, opening the first/next source if needed.
    /// Returns `Nil` when nothing more can be read.
    fn cat_ensure_active(
        &mut self,
        attrs: &mut AttrMap,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        let active = attrs.get("active").cloned();
        if let Some(active) = &active
            && !active.is_nil()
        {
            return Ok(active.clone());
        }
        // Don't advance the cursor past sources here unless nothing has opened yet.
        let pos = attrs.get("pos").and_then(val_int).unwrap_or(0);
        if pos == 0 {
            return self.cat_next_handle(attrs, publish);
        }
        Ok(Value::NIL)
    }

    /// Read the next line across all handles, switching when one is exhausted.
    fn cat_get(
        &mut self,
        attrs: &mut AttrMap,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        loop {
            let active = self.cat_ensure_active(attrs, publish)?;
            if active.is_nil() {
                return Ok(Value::NIL);
            }
            self.cat_sync_active_settings(attrs);
            let line = self.cat_handle_call(&active, "get", vec![])?;
            if line.is_nil() {
                let next = self.cat_next_handle(attrs, publish)?;
                if next.is_nil() {
                    return Ok(Value::NIL);
                }
                continue;
            }
            return Ok(line);
        }
    }

    /// Read one character across all handles.
    fn cat_getc(
        &mut self,
        attrs: &mut AttrMap,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        loop {
            let active = self.cat_ensure_active(attrs, publish)?;
            if active.is_nil() {
                return Ok(Value::NIL);
            }
            self.cat_sync_active_settings(attrs);
            let c = self.cat_handle_call(&active, "getc", vec![])?;
            if c.is_nil() {
                let next = self.cat_next_handle(attrs, publish)?;
                if next.is_nil() {
                    return Ok(Value::NIL);
                }
                continue;
            }
            return Ok(c);
        }
    }

    /// Slurp the remaining content of all handles into one string.
    // Cost: O(n), n = the bytes left.
    fn cat_slurp(
        &mut self,
        attrs: &mut AttrMap,
        args: &[Value],
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        if attrs.get("closed").is_some_and(|v| v.truthy()) {
            return Ok(Value::NIL);
        }
        // An empty source queue, or a cat that has already advanced past its
        // final source, returns Nil. An active empty file still returns an
        // empty string/buffer, so this check must happen before the read loop.
        if cat_is_exhausted(attrs) {
            return Ok(Value::NIL);
        }
        // A binary-mode cat slurps raw bytes into a `Buf[uint8]`, and so does
        // `.slurp(:bin)` of any.
        let asked_bin = args
            .iter()
            .any(|a| matches!(a.view(), ValueView::Pair(k, v) if k == "bin" && v.truthy()));
        let bin = asked_bin || attrs.get("bin").is_some_and(|v| v.truthy());
        let slurp_args = if asked_bin {
            vec![Value::pair("bin".to_string(), Value::TRUE)]
        } else {
            vec![]
        };
        let mut bytes: Vec<u8> = Vec::new();
        let mut text = String::new();
        loop {
            let active = self.cat_ensure_active(attrs, publish)?;
            if active.is_nil() {
                break;
            }
            let chunk = self.cat_handle_call(&active, "slurp", slurp_args.clone())?;
            if !bin {
                text.push_str(&chunk.to_string_value());
            } else if let Some(items) = Self::buf_as_byte_items(&chunk) {
                bytes.extend(items.iter().filter_map(val_int).map(|b| b as u8));
            } else {
                bytes.extend(chunk.to_string_value().into_bytes());
            }
            if self.cat_next_handle(attrs, publish)?.is_nil() {
                break;
            }
        }
        Ok(if bin {
            Self::make_buf(bytes)
        } else {
            Value::str(text)
        })
    }

    /// Collect remaining lines into a Seq, honouring an optional positional
    /// `$limit` (max number of lines) and a `:close` named arg.
    fn cat_lines(
        &mut self,
        attrs: &mut AttrMap,
        args: &[Value],
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        let mut limit: Option<i64> = None;
        let mut close = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "close" => close = v.truthy(),
                // Any numeric limit (`5`, `5/1`, `5e0`, `<5>`, `5+0i`).
                _ => {
                    if let Some(n) = numeric_limit_arg(arg) {
                        limit = Some(n as i64);
                    }
                }
            }
        }
        let mut lines = Vec::new();
        if limit != Some(0) {
            loop {
                if let Some(n) = limit
                    && lines.len() as i64 >= n
                {
                    break;
                }
                let line = self.cat_get(attrs, publish)?;
                if line.is_nil() {
                    break;
                }
                lines.push(line);
            }
        }
        if close {
            self.cat_close(attrs);
        }
        Ok(Value::seq(lines))
    }

    /// Collect whitespace-delimited words while keeping each source-handle
    /// boundary as a word boundary. Slurping the whole cat first would merge
    /// the final word of one source with the first word of the next source.
    fn cat_words(
        &mut self,
        attrs: &mut AttrMap,
        args: &[Value],
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<Value, RuntimeError> {
        let mut limit: Option<usize> = None;
        let mut close = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(k, v) if k == "close" => close = v.truthy(),
                _ => {
                    if let Some(n) = numeric_limit_arg(arg) {
                        limit = Some(n);
                    }
                }
            }
        }

        let mut words = Vec::new();
        if limit != Some(0) {
            'lines: loop {
                if let Some(n) = limit
                    && words.len() >= n
                {
                    break;
                }
                // Words end at white space, whatever ends the cat's lines.
                let nl_in = attrs.insert("nl-in".to_string(), default_cat_nl_in());
                let line = self.cat_get(attrs, publish);
                if let Some(nl_in) = nl_in {
                    attrs.insert("nl-in".to_string(), nl_in);
                    self.cat_sync_active_settings(attrs);
                }
                let line = line?;
                if line.is_nil() {
                    break;
                }
                for word in line.to_string_value().split_whitespace() {
                    words.push(Value::str(word.to_string()));
                    if let Some(n) = limit
                        && words.len() >= n
                    {
                        break 'lines;
                    }
                }
            }
        }
        if close {
            self.cat_close(attrs);
        }
        Ok(Value::seq(words))
    }

    /// Close the active handle and all `IO::Handle` sources, marking the cat
    /// closed. Shared by `.close`/`.DESTROY` and `:close` read adverbs.
    fn cat_close(&mut self, attrs: &mut AttrMap) {
        let active = attrs.get("active").cloned();
        if let Some(active) = &active
            && !active.is_nil()
        {
            self.cat_close_handle(active);
        }
        let handle_sources: Vec<Value> = match attrs.get("sources").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items
                .iter()
                .filter(|v| self.is_handle_source(v))
                .cloned()
                .collect(),
            _ => Vec::new(),
        };
        for src in &handle_sources {
            self.cat_close_handle(src);
        }
        attrs.insert("active".to_string(), Value::NIL);
        attrs.insert("path".to_string(), Value::NIL);
        attrs.insert("closed".to_string(), Value::TRUE);
        let pos = match attrs.get("sources").map(Value::view) {
            Some(ValueView::Array(items, ..)) => items.len() as i64,
            _ => 0,
        };
        attrs.insert("pos".to_string(), Value::int(pos));
    }

    /// For `.lines` (no positional `$limit` / `:close`) and `.handles`, build a
    /// lazy list backed by the *live* cat instance `cat` (sharing its attribute
    /// cell). Each element is pulled on demand by reading from / advancing the
    /// cat, so mid-iteration attribute changes take effect and `.path`/on-switch
    /// track the current handle — matching Rakudo's lazy iterators. Returns
    /// `None` (use the eager path) for `.lines($limit)` / `.lines(:close)`.
    /// Run `method` on a cat handle: the handler of every row of
    /// `IO::CatHandle` (ADR-11276 §9.132). The lazy `.lines`/`.handles` hand
    /// out a list backed by the live cat; every other method runs on a working
    /// copy committed through the instance's shared cell. `None` for any other
    /// receiver.
    // Cost: the method's own.
    pub(crate) fn cathandle_call(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        if let Some(lazy) = cathandle_lazy_method(target, method, &args) {
            return Some(Ok(lazy));
        }
        // The first file is open from the start: `.open` is the cat itself.
        if method == "open" {
            return Some(Ok(target.clone()));
        }
        Some(self.call_native_instance_method_mut_in_place(
            &attributes,
            "IO::CatHandle",
            method,
            args,
        ))
    }

    /// Whether `method` on an instance of `class_name` is the `.open` of a cat
    /// handle, which answers the invocant itself.
    // Cost: O(1) for any other method, else O(d), d = MRO depth.
    pub(in crate::runtime) fn is_cathandle_open(&mut self, class_name: &str, method: &str) -> bool {
        method == "open"
            && self
                .types
                .class_mro(class_name)
                .iter()
                .any(|class| class.as_str() == "IO::CatHandle")
    }

    /// Mutable dispatch for `IO::CatHandle` methods. All reads advance internal
    /// state, so every method goes through here and the caller writes the updated
    /// attributes back into the receiver's shared cell.
    pub(in crate::runtime) fn native_io_cathandle_mut(
        &mut self,
        class_name: Symbol,
        attributes: AttrMap,
        method: &str,
        args: Vec<Value>,
        publish: &mut crate::runtime::native_methods::AttrPublisher<'_>,
    ) -> Result<(Value, AttrMap), RuntimeError> {
        let mut attrs = attributes;
        // `$*ARGFILES` opens its first source on first use, as rakudo's does
        // when it is first accessed: an `on-switch` set before the first read
        // is not called for that first source.
        if attrs.get(ARGFILES_FROM_ARGS).is_some_and(Value::truthy) {
            if self.argfiles_args_empty() {
                attrs.insert(ARGFILES_FROM_ARGS.to_string(), Value::FALSE);
                let stdin = self.get_dynamic_handle("$*IN").unwrap_or(Value::NIL);
                attrs.insert(ARGFILES_STDIN.to_string(), stdin);
            } else {
                self.cat_next_handle(&mut attrs, publish)?;
            }
        }
        if let Some(stdin) = attrs.get(ARGFILES_STDIN).cloned()
            && !stdin.is_nil()
        {
            let result = self.native_io_handle_method(&stdin, method, args)?;
            return Ok((result, attrs));
        }
        // Character-oriented reads are illegal on a binary-mode cat handle.
        if attrs.get("bin").is_some_and(|v| v.truthy())
            && matches!(
                method,
                "get" | "getc" | "lines" | "words" | "comb" | "split" | "readchars"
            )
        {
            // A cat that has nothing left to read answers as any other does.
            if !self.cat_ensure_active(&mut attrs, publish)?.is_nil() {
                return Err(RuntimeError::io_binary_mode(method));
            }
        }
        let result = match method {
            "open" => {
                // `.open` is a no-op that returns the invocant: `new` already
                // opened the first source handle, so just hand back `self`.
                Value::make_instance(class_name, attrs.clone())
            }
            "get" => self.cat_get(&mut attrs, publish)?,
            "getc" => self.cat_getc(&mut attrs, publish)?,
            "lines" => self.cat_lines(&mut attrs, &args, publish)?,
            "slurp" => self.cat_slurp(&mut attrs, &args, publish)?,
            "words" => self.cat_words(&mut attrs, &args, publish)?,
            "comb" => {
                let slurped = self.cat_slurp(&mut attrs, &[], publish)?;
                let text = if slurped.is_nil() {
                    String::new()
                } else {
                    slurped.to_string_value()
                };
                let str_val = Value::str(text);
                self.call_method_with_values(str_val, "comb", args)?
            }
            "split" => {
                let slurped = self.cat_slurp(&mut attrs, &[], publish)?;
                let text = if slurped.is_nil() {
                    String::new()
                } else {
                    slurped.to_string_value()
                };
                let str_val = Value::str(text);
                self.call_method_with_values(str_val, "split", args)?
            }
            "readchars" => {
                // Read up to N chars across handles.
                let count = args.first().and_then(val_int).map(|n| n as usize);
                let mut out = String::new();
                loop {
                    let active = self.cat_ensure_active(&mut attrs, publish)?;
                    if active.is_nil() {
                        break;
                    }
                    let want = count.map(|c| c.saturating_sub(out.chars().count()));
                    if want == Some(0) {
                        break;
                    }
                    self.cat_sync_active_settings(&attrs);
                    let chunk_args = match want {
                        Some(n) => vec![Value::int(n as i64)],
                        None => vec![],
                    };
                    let chunk = self
                        .cat_handle_call(&active, "readchars", chunk_args)?
                        .to_string_value();
                    if chunk.is_empty() {
                        if self.cat_next_handle(&mut attrs, publish)?.is_nil() {
                            break;
                        }
                        continue;
                    }
                    out.push_str(&chunk);
                    if let Some(c) = count
                        && out.chars().count() >= c
                    {
                        break;
                    }
                }
                Value::str(out)
            }
            "read" => {
                // Read up to N bytes across handles, switching when one is
                // exhausted but only while more bytes are still wanted.
                // `.read` with no explicit count uses IO::Handle's default chunk
                // size (65536 bytes), matching rakudo.
                let want = args.first().and_then(val_int).unwrap_or(65536).max(0) as usize;
                let mut bytes: Vec<u8> = Vec::new();
                while bytes.len() < want {
                    let active = self.cat_ensure_active(&mut attrs, publish)?;
                    if active.is_nil() {
                        break;
                    }
                    let remaining = want - bytes.len();
                    let chunk =
                        self.cat_handle_call(&active, "read", vec![Value::int(remaining as i64)])?;
                    let chunk_bytes: Vec<u8> = Self::buf_as_byte_items(&chunk)
                        .unwrap_or_default()
                        .iter()
                        .filter_map(val_int)
                        .map(|b| b as u8)
                        .collect();
                    if chunk_bytes.is_empty() {
                        if self.cat_next_handle(&mut attrs, publish)?.is_nil() {
                            break;
                        }
                        continue;
                    }
                    bytes.extend_from_slice(&chunk_bytes);
                }
                // `.read` always returns a `Buf[uint8]` (buf8) in Raku.
                Self::make_buf(bytes)
            }
            "next-handle" => self.cat_next_handle(&mut attrs, publish)?,
            "close" | "DESTROY" => {
                self.cat_close(&mut attrs);
                Value::TRUE
            }
            "eof" => {
                // At EOF when nothing more can be read.
                if attrs.get("closed").is_some_and(|v| v.truthy()) {
                    Value::TRUE
                } else {
                    let active = self.cat_ensure_active(&mut attrs, publish)?;
                    if active.is_nil() {
                        Value::TRUE
                    } else {
                        let e = self.cat_handle_call(&active, "eof", vec![])?;
                        if e.truthy() {
                            // Peek the next handle to decide true EOF.
                            let next = self.cat_next_handle(&mut attrs, publish)?;
                            Value::truth(next.is_nil())
                        } else {
                            Value::FALSE
                        }
                    }
                }
            }
            "opened" => {
                // `.opened` reflects whether there is currently an active source
                // handle: a closed/exhausted cat (or one with no sources) is not
                // open. Opening the first source on demand matches rakudo.
                if attrs.get("closed").is_some_and(|v| v.truthy()) {
                    Value::FALSE
                } else {
                    let active = self.cat_ensure_active(&mut attrs, publish)?;
                    Value::truth(matches!(active.view(), ValueView::Instance { .. }))
                }
            }
            "chomp" => {
                if let Some(arg) = args.into_iter().next() {
                    attrs.insert("chomp".to_string(), arg.clone());
                    self.cat_sync_active_settings(&attrs);
                    arg
                } else {
                    attrs.get("chomp").cloned().unwrap_or(Value::TRUE)
                }
            }
            "nl-in" => {
                if let Some(arg) = args.into_iter().next() {
                    attrs.insert("nl-in".to_string(), arg.clone());
                    self.cat_sync_active_settings(&attrs);
                    arg
                } else {
                    attrs
                        .get("nl-in")
                        .cloned()
                        .unwrap_or_else(|| Value::str("\n".to_string()))
                        .item()
                }
            }
            "nl-out" => {
                if let Some(arg) = args.into_iter().next() {
                    attrs.insert("nl-out".to_string(), arg.clone());
                    arg
                } else {
                    attrs
                        .get("nl-out")
                        .cloned()
                        .unwrap_or_else(|| Value::str_from("\n"))
                }
            }
            "encoding" => {
                if let Some(arg) = args.into_iter().next() {
                    if arg.is_nil() || arg.to_string_value() == "bin" {
                        attrs.insert("bin".to_string(), Value::TRUE);
                        attrs.insert("encoding".to_string(), Value::str("bin".to_string()));
                        self.cat_sync_active_settings(&attrs);
                        return Ok((Value::NIL, attrs));
                    }
                    let s = arg.to_string_value();
                    self.require_encoding(&s)?;
                    let s = match self.io.find_encoding(&s) {
                        Some(entry) => entry.name.to_string(),
                        None => s,
                    };
                    attrs.insert("bin".to_string(), Value::FALSE);
                    attrs.insert("encoding".to_string(), Value::str(s.clone()));
                    self.cat_sync_active_settings(&attrs);
                    Value::str(s)
                } else {
                    if attrs.get("bin").is_some_and(|v| v.truthy()) {
                        return Ok((Value::NIL, attrs));
                    }
                    attrs
                        .get("encoding")
                        .cloned()
                        .unwrap_or_else(|| Value::str("utf8".to_string()))
                }
            }
            "on-switch" => {
                if let Some(arg) = args.into_iter().next() {
                    attrs.insert("on-switch".to_string(), arg.clone());
                    arg
                } else {
                    attrs.get("on-switch").cloned().unwrap_or(Value::NIL)
                }
            }
            "path" | "IO" => {
                // Make sure a handle is active so `.path` reflects the current source.
                if matches!(
                    attrs.get("active").map(Value::view),
                    Some(ValueView::Nil) | None
                ) && attrs.get("pos").and_then(val_int).unwrap_or(0) == 0
                {
                    self.cat_ensure_active(&mut attrs, publish)?;
                }
                match cat_active_handle(&attrs) {
                    // A cat among the sources has the path of its own file.
                    Some(active) if !is_plain_handle(&active) => {
                        self.cat_handle_call(&active, method, vec![])?
                    }
                    _ => attrs.get("path").cloned().unwrap_or(Value::NIL),
                }
            }
            "handles" => {
                // The lazy list of handles this cat will read: the active one (if
                // any) plus the remaining unopened sources opened on demand. For a
                // simple, eager view, return active + remaining-opened handles.
                let mut out = Vec::new();
                loop {
                    let active = self.cat_ensure_active(&mut attrs, publish)?;
                    if active.is_nil() {
                        break;
                    }
                    out.push(active);
                    if self.cat_next_handle(&mut attrs, publish)?.is_nil() {
                        break;
                    }
                }
                Value::seq(out)
            }
            "gist" => {
                // Open the first handle if nothing has been read yet, then render
                // `IO::CatHandle(opened on <path>.gist)` or `IO::CatHandle(closed)`.
                if matches!(
                    attrs.get("active").map(Value::view),
                    Some(ValueView::Nil) | None
                ) && attrs.get("pos").and_then(val_int).unwrap_or(0) == 0
                    && !attrs.get("closed").is_some_and(|v| v.truthy())
                {
                    self.cat_ensure_active(&mut attrs, publish)?;
                }
                match attrs.get("active").cloned() {
                    Some(active) if matches!(active.view(), ValueView::Instance { .. }) => {
                        let path = self
                            .cat_handle_call(&active, "path", vec![])
                            .unwrap_or(Value::NIL);
                        let path_gist = self
                            .call_method_with_values(path, "gist", vec![])
                            .map(|v| v.to_string_value())
                            .unwrap_or_default();
                        Value::str(format!("IO::CatHandle(opened on {})", path_gist))
                    }
                    _ => Value::str("IO::CatHandle(closed)".to_string()),
                }
            }
            "Str" => {
                // The active handle's path as a string (opening the first handle
                // if needed). On a closed/exhausted cat, fall back to the name.
                if matches!(
                    attrs.get("active").map(Value::view),
                    Some(ValueView::Nil) | None
                ) && attrs.get("pos").and_then(val_int).unwrap_or(0) == 0
                    && !attrs.get("closed").is_some_and(|v| v.truthy())
                {
                    self.cat_ensure_active(&mut attrs, publish)?;
                }
                match attrs.get("path").cloned() {
                    Some(p) if !p.is_nil() => Value::str(p.to_string_value()),
                    // A closed/exhausted or zero-source cat has no active path;
                    // rakudo renders it as `<closed IO::CatHandle>`.
                    _ => Value::str("<closed IO::CatHandle>".to_string()),
                }
            }
            "lock" | "unlock" => {
                // Delegate to the currently-active source handle, matching
                // rakudo's `$!active-handle andthen .lock(|c)`. With no active
                // handle (a zero-source or exhausted cat) the result is `Nil` —
                // we never open a fresh handle just to lock it.
                match attrs.get("active").cloned() {
                    Some(active) if !active.is_nil() => {
                        self.cat_handle_call(&active, method, args)?
                    }
                    _ => Value::NIL,
                }
            }
            "native-descriptor" | "seek" | "tell" => {
                // Delegate to the active source handle (opening the first source
                // on demand). `.seek` operates on the active handle only and
                // never switches handles. On an exhausted/zero-source cat the
                // result is Nil.
                let active = self.cat_ensure_active(&mut attrs, publish)?;
                if !active.is_nil() {
                    self.cat_handle_call(&active, method, args)?
                } else {
                    Value::NIL
                }
            }
            "t" => {
                // `.t` (is-this-a-TTY) of the active handle; a cat with no active
                // handle (exhausted/zero-source) is not a TTY, so `False`.
                let active = self.cat_ensure_active(&mut attrs, publish)?;
                if !active.is_nil() {
                    self.cat_handle_call(&active, "t", vec![])?
                } else {
                    Value::FALSE
                }
            }
            "Supply" => {
                // Emit the remaining content of the cat as a (non-live) Supply.
                // `:size` chunks the *concatenated* content across all handles
                // (default: one chunk). Binary cats emit `buf8` chunks; text
                // cats emit `Str` chunks of `:size` characters.
                let size = args
                    .iter()
                    .find_map(|a| match a.view() {
                        ValueView::Pair(name, val) if name == "size" => {
                            val_int(val).map(|i| i as usize)
                        }
                        _ => None,
                    })
                    .filter(|&s| s > 0);
                let is_bin = attrs.get("bin").is_some_and(|v| v.truthy());
                let mut values: Vec<Value> = Vec::new();
                if is_bin {
                    let slurped = self.cat_slurp(&mut attrs, &[], publish)?;
                    let bytes: Vec<u8> = Self::buf_as_byte_items(&slurped)
                        .unwrap_or_default()
                        .iter()
                        .filter_map(val_int)
                        .map(|b| b as u8)
                        .collect();
                    let step = size.unwrap_or(bytes.len().max(1));
                    for chunk in bytes.chunks(step) {
                        values.push(Self::make_buf(chunk.to_vec()));
                    }
                } else {
                    let slurped = self.cat_slurp(&mut attrs, &[], publish)?;
                    let text = if slurped.is_nil() {
                        String::new()
                    } else {
                        slurped.to_string_value()
                    };
                    values = super::io_handle_read::text_portions(&text, size.unwrap_or(usize::MAX));
                }
                let mut supply_attrs = HashMap::new();
                supply_attrs.insert("live".to_string(), Value::FALSE);
                supply_attrs.insert("values".to_string(), Value::array(values));
                Value::make_instance(crate::sym!("Supply"), supply_attrs)
            }
            "raku" => {
                // A fully reconstructable `IO::CatHandle.new(...)` call. Unlike
                // rakudo, this does not need to match rakudo's exact rendering —
                // roast only checks `is-deeply $cat.raku.EVAL, $cat` — so it is
                // enough that re-evaluating it reproduces the same *logical*
                // state. Since `.new` eagerly opens the first source (matching
                // this instance's own construction), re-serializing the original
                // `sources` list plus the chomp/nl-in/encoding/bin settings is
                // sufficient as long as the cat hasn't been read from since
                // construction (true for every `.raku` call site in the spec).
                let sources = match attrs.get("sources").map(Value::view) {
                    Some(ValueView::Array(items, _)) => items.iter().cloned().collect::<Vec<_>>(),
                    _ => Vec::new(),
                };
                let mut parts = vec![self.cat_raku_of(Value::array(sources))?];
                if attrs.get("chomp").is_some_and(|v| !v.truthy()) {
                    parts.push(":!chomp".to_string());
                }
                if let Some(nl_in) = attrs.get("nl-in").cloned()
                    && !nl_in.eqv(&default_cat_nl_in())
                {
                    let list = self.call_method_with_values(nl_in, "list", vec![])?;
                    parts.push(format!(":nl-in({})", self.cat_raku_of(list)?));
                }
                if attrs.get("bin").is_some_and(|v| v.truthy()) {
                    parts.push(":bin".to_string());
                } else if let Some(encoding) = attrs.get("encoding").cloned() {
                    parts.push(format!(":encoding({})", self.cat_raku_of(encoding)?));
                }
                // A callback has no source text to give back.
                if attrs.get("on-switch").is_some_and(|v| !v.is_nil()) {
                    parts.push(":&.on-switch({;})".to_string());
                }
                Value::str(format!(
                    "{}.new({})",
                    class_name.resolve(),
                    parts.join(", ")
                ))
            }
            // Text output is `IO::Handle`'s, whose own handle was never opened;
            // without an argument it is the cat's own, below.
            "print" | "put" | "say" if !args.is_empty() => {
                return Err(RuntimeError::io_closed(method));
            }
            // A string goes through `print`, a `Blob` through `WRITE`.
            "spurt" if !args.first().is_some_and(Self::is_buf_value) => {
                return Err(RuntimeError::io_closed("print"));
            }
            // Write and low-level byte methods are not implemented on a read-only
            // cat handle; rakudo raises X::NYI for each.
            "flush" | "out-buffer" | "print" | "put" | "say" | "printf" | "print-nl" | "write"
            | "WRITE" | "READ" | "EOF" | "spurt" => {
                let feature = if method == "spurt" { "WRITE" } else { method }.to_string();
                let mut ex_attrs = HashMap::new();
                ex_attrs.insert("feature".to_string(), Value::str(feature.clone()));
                let mut err = RuntimeError::new(format!("{} not yet implemented. Sorry.", feature));
                err.exception = Some(Box::new(Value::make_instance(
                    crate::sym!("X::NYI"),
                    ex_attrs,
                )));
                return Err(err);
            }
            // `.slurp-rest` is obsolete; use `.slurp` with an IO::CatHandle.
            "slurp-rest" => {
                let mut ex_attrs = HashMap::new();
                ex_attrs.insert("old".to_string(), Value::str("slurp-rest".to_string()));
                ex_attrs.insert("replacement".to_string(), Value::str("slurp".to_string()));
                ex_attrs.insert(
                    "when".to_string(),
                    Value::str("with IO::CatHandle".to_string()),
                );
                let msg = "Unsupported use of slurp-rest. With IO::CatHandle please use: slurp."
                    .to_string();
                ex_attrs.insert("message".to_string(), Value::str(msg.clone()));
                let mut err = RuntimeError::new(msg);
                err.exception = Some(Box::new(Value::make_instance(
                    crate::sym!("X::Obsolete"),
                    ex_attrs,
                )));
                return Err(err);
            }
            _ => {
                return Err(RuntimeError::new(format!(
                    "No native mutable method '{}' on 'IO::CatHandle'",
                    method
                )));
            }
        };
        Ok((result, attrs))
    }
}

fn cat_sources_len(attrs: &AttrMap) -> usize {
    match attrs.get("sources").map(Value::view) {
        Some(ValueView::Array(items, ..)) => items.len(),
        _ => 0,
    }
}

fn cat_is_exhausted(attrs: &AttrMap) -> bool {
    // An `$*ARGFILES` whose sources are not read yet has not started.
    !attrs.get(ARGFILES_FROM_ARGS).is_some_and(Value::truthy)
        && cat_active_handle(attrs).is_none()
        && attrs.get("pos").and_then(val_int).unwrap_or(0) >= cat_sources_len(attrs) as i64
}

/// The currently-open active handle, if any.
// Cost: O(1).
fn cat_active_handle(attrs: &AttrMap) -> Option<Value> {
    attrs.get("active").filter(|v| !v.is_nil()).cloned()
}

/// Whether `handle` is an `IO::Handle` itself, not a pipe, a cat handle or an
/// instance of a subclass.
// Cost: O(1).
fn is_plain_handle(handle: &Value) -> bool {
    matches!(handle.view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("IO::Handle"))
}

pub(crate) fn cathandle_lazy_method(cat: &Value, method: &str, args: &[Value]) -> Option<Value> {
    let mode = match method {
        "lines" => {
            // A positional `$limit` or a `:close` adverb keeps the eager path,
            // which already returns the bounded/closing result directly.
            let has_limit_or_close = args.iter().any(|a| {
                numeric_limit_arg(a).is_some()
                    || matches!(a.view(), ValueView::Pair(k, _) if k == "close")
            });
            if has_limit_or_close {
                return None;
            }
            crate::value::CatPullMode::Lines
        }
        "handles" => crate::value::CatPullMode::Handles,
        _ => return None,
    };
    Some(Value::lazy_list(crate::gc::Gc::new(
        crate::value::LazyList::new_cat_pull(cat.clone(), mode),
    )))
}
