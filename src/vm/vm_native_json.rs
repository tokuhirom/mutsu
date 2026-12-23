//! VM-side dispatch for `Rakudo::Internals::JSON.to-json` / `.from-json`.
//!
//! This is a **core Rakudo class**, not an ecosystem module: `raku -e 'say
//! Rakudo::Internals::JSON.to-json({a => 1})'` resolves with no `use`, so
//! answering it from Rust is ordinary core surface, not a BATTERIES.md rung-3
//! provider. zef reaches for it on every metadata read
//! (`vendor/zef/lib/Zef.rakumod`), and so do OpenSSL's `%?RESOURCES` loading
//! and JSON::JWT.
//!
//! The `JSON::Fast` / `JSON::Tiny` name-keyed providers that used to live here
//! are **gone**. Both are vendored batteries now and run their own upstream
//! source like any other module: `JSON::Tiny` since #8183/#8203,
//! `JSON::Fast` since #8226 (`modules/JSON-Fast/`). (`Test` went the same way
//! in #7566.)

use super::*;
use crate::runtime::json::{self, ToJsonOpts};
use crate::value::Value;
use crate::value::ValueMap;

impl Interpreter {
    /// Pre-convert to-json subject args: user instances doing Associative
    /// (or Positional) serialize via their `.list` (JSON::Fast's
    /// pretty/unpretty-associative and -positional iterate exactly that), so
    /// deep-replace them with plain Hash/Array values the pure serializer
    /// understands. Named (Pair) args are left alone.
    // Cost: O(n), n = values visited in the subject's aggregate tree.
    fn prepare_to_json_args(&mut self, args: Vec<Value>) -> Result<Vec<Value>, RuntimeError> {
        let mut prepared = Vec::with_capacity(args.len());
        for arg in args {
            let value = match arg.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => arg,
                _ if self.json_subject_needs_prepare(&arg, 0)? => {
                    self.prepare_to_json_subject(&arg, 0)?
                }
                _ => arg,
            };
            prepared.push(value);
        }
        Ok(prepared)
    }

    /// Cheap read-only scan: does the subject contain an Associative/Positional
    /// user instance anywhere? Avoids deep-rebuilding plain data.
    // Cost: O(n), n = values visited in the subject's aggregate tree.
    fn json_subject_needs_prepare(
        &mut self,
        val: &Value,
        depth: usize,
    ) -> Result<bool, RuntimeError> {
        if depth >= json::MAX_JSON_DEPTH {
            return Err(json_depth_error());
        }
        match val.view() {
            ValueView::Instance { .. }
            | ValueView::Mixin(..)
            | ValueView::CustomTypeInstance(..) => Ok(self.type_matches_value("Associative", val)
                || self.type_matches_value("Positional", val)),
            ValueView::Array(arr, _) => {
                let items = arr.items().to_vec();
                for item in &items {
                    if self.json_subject_needs_prepare(item, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            ValueView::Seq(items) => {
                // A List over a `.map`/`.grep` that has not run yet holds
                // nothing until it is read (#23377).
                self.reify_seq_body(&items)?;
                let items = items.to_vec();
                for item in &items {
                    if self.json_subject_needs_prepare(item, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            ValueView::Slip(items) => {
                let items = items.to_vec();
                for item in &items {
                    if self.json_subject_needs_prepare(item, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            ValueView::Hash(h) => {
                let values: Vec<Value> = h.map.values().cloned().collect();
                for value in &values {
                    if self.json_subject_needs_prepare(value, depth + 1)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            ValueView::Scalar(inner) => {
                let inner = inner.clone();
                self.json_subject_needs_prepare(&inner, depth + 1)
            }
            ValueView::ContainerRef(_) => {
                self.json_subject_needs_prepare(&val.deref_container(), depth + 1)
            }
            _ => Ok(false),
        }
    }

    // Cost: O(n), n = values visited in the subject's aggregate tree.
    fn prepare_to_json_subject(
        &mut self,
        val: &Value,
        depth: usize,
    ) -> Result<Value, RuntimeError> {
        if depth >= json::MAX_JSON_DEPTH {
            return Err(json_depth_error());
        }
        match val.view() {
            ValueView::Instance { .. }
            | ValueView::Mixin(..)
            | ValueView::CustomTypeInstance(..) => {
                let assoc = self.type_matches_value("Associative", val);
                let positional = self.type_matches_value("Positional", val);
                if !assoc && !positional {
                    return Ok(val.clone());
                }
                let Ok(listed) = self.try_compiled_method_or_interpret(val.clone(), "list", vec![])
                else {
                    return Ok(val.clone());
                };
                let items: Vec<Value> = match listed.view() {
                    ValueView::Array(arr, _) => arr.items().to_vec(),
                    ValueView::Seq(items) => items.to_vec(),
                    ValueView::Slip(items) => items.to_vec(),
                    _ => return Ok(val.clone()),
                };
                if assoc {
                    // Associative wins over Positional (JSON::Fast dispatch
                    // order); elements are Pairs.
                    let mut map = ValueMap::default();
                    for item in &items {
                        match item.view() {
                            ValueView::Pair(k, v) => {
                                map.insert(k.clone(), self.prepare_to_json_subject(v, depth + 1)?);
                            }
                            ValueView::ValuePair(k, v) => {
                                map.insert(
                                    k.to_string_value(),
                                    self.prepare_to_json_subject(v, depth + 1)?,
                                );
                            }
                            _ => {}
                        }
                    }
                    Ok(Value::hash_with_data(Value::hash_arc(map)))
                } else {
                    let items: Result<Vec<_>, _> = items
                        .iter()
                        .map(|i| self.prepare_to_json_subject(i, depth + 1))
                        .collect();
                    Ok(Value::real_array(items?))
                }
            }
            ValueView::Array(arr, kind) => {
                let items: Result<Vec<Value>, _> = arr
                    .items()
                    .iter()
                    .map(|i| self.prepare_to_json_subject(i, depth + 1))
                    .collect();
                Ok(Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(items?)),
                    kind,
                ))
            }
            ValueView::Hash(h) => {
                let mut map = ValueMap::default();
                for (key, value) in &h.map {
                    map.insert(key.clone(), self.prepare_to_json_subject(value, depth + 1)?);
                }
                Ok(Value::hash_with_data(Value::hash_arc(map)))
            }
            ValueView::Scalar(inner) => {
                let inner = inner.clone();
                self.prepare_to_json_subject(&inner, depth + 1)
            }
            ValueView::ContainerRef(_) => {
                self.prepare_to_json_subject(&val.deref_container(), depth + 1)
            }
            ValueView::Seq(items) => {
                let items: Result<Vec<Value>, _> = items
                    .to_vec()
                    .iter()
                    .map(|i| self.prepare_to_json_subject(i, depth + 1))
                    .collect();
                Ok(Value::array(items?))
            }
            _ => Ok(val.clone()),
        }
    }

    /// Base `to-json` options for this call site. The `use JSON::Fast
    /// <immutable !pretty ...>` import list used to seed these; that provider
    /// is gone (#8226), and `Rakudo::Internals::JSON` has no import list of its
    /// own, so only the `$*JSON_NAN_INF_SUPPORT` dynamic variable remains.
    /// Explicit named args override these in `native_to_json`.
    fn base_to_json_opts(&self) -> ToJsonOpts {
        ToJsonOpts {
            nan_inf_support: self
                .get_dynamic_var("*JSON_NAN_INF_SUPPORT")
                .map(|v| v.truthy())
                .unwrap_or(false),
            // Rakudo's `Rakudo::Internals::JSON.to-json` is compact unless asked
            // otherwise (`:pretty`), unlike JSON::Fast's `to-json`.
            pretty: false,
            ..ToJsonOpts::default()
        }
    }

    /// The core `from-json` / `to-json` subs: rakudo's setting still declares
    /// both (`core_epilogue`, `is DEPRECATED("JSON::Fast, JSON::Tiny or
    /// JSON::Pretty from https://raku.land/")`) as thin wrappers over
    /// `Rakudo::Internals::JSON`, so they resolve with no `use`. Each call is
    /// recorded for the exit-time deprecation report. A `from-json` that a
    /// module exports, or that the program declares, wins over this one by the
    /// usual routine lookup (#21776).
    // Cost: as `try_rakudo_internals_json_method`, plus one deprecation record.
    pub(crate) fn builtin_core_json(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let file = self
            .env()
            .get("*PROGRAM-NAME")
            .map(|v| v.deref_container().to_string_value())
            .unwrap_or_default();
        crate::runtime::deprecation::record_deprecation(
            "Sub",
            name,
            "GLOBAL",
            "JSON::Fast, JSON::Tiny or JSON::Pretty from https://raku.land/",
            &file,
            self.cur_source_line,
        );
        let target = Value::package(crate::sym!("Rakudo::Internals::JSON"));
        self.try_rakudo_internals_json_method(&target, name, args)
            .unwrap_or_else(|| Err(RuntimeError::new(format!("Unknown JSON routine '{name}'"))))
    }

    /// Dispatch `Rakudo::Internals::JSON.from-json` / `.to-json`. Unlike the
    /// module-provided `to-json`/`from-json` subs, this is a core Rakudo class
    /// always available (used by e.g. OpenSSL's `%?RESOURCES` loading and
    /// JSON::JWT), so it is not gated on a JSON module being loaded. Returns
    /// `Some` when the invocant is the `Rakudo::Internals::JSON` type object and
    /// the method is one of the two JSON routines.
    // Cost: O(n log n + b), n = values encoded or input bytes parsed, b = output bytes.
    pub(crate) fn try_rakudo_internals_json_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "to-json" | "from-json") {
            return None;
        }
        let ValueView::Package(name) = target.view() else {
            return None;
        };
        if name.as_str() != "Rakudo::Internals::JSON" {
            return None;
        }
        let (clean_args, _) = self.sanitize_call_args(args);
        Some(match method {
            "to-json" => self
                .prepare_to_json_args(clean_args)
                .and_then(|args| native_to_json(&args, self.base_to_json_opts())),
            // `Rakudo::Internals::JSON.from-json(Str)` takes no `:immutable`.
            "from-json" => native_from_json(&clean_args, false),
            _ => unreachable!(),
        })
    }
}

// Cost: O(n log n + b), n = values encoded, b = output bytes.
fn native_to_json(args: &[Value], base_opts: ToJsonOpts) -> Result<Value, RuntimeError> {
    let mut opts = base_opts;
    let mut subject: Option<&Value> = None;
    for arg in args {
        match arg.view() {
            ValueView::Pair(name, val) => apply_to_json_named(&mut opts, name, val),
            // Only the `Pair` flavour is a named argument (ADR-0021); a
            // `ValuePair` is a positional Pair, e.g. a subject held in a variable.
            _ if subject.is_none() => subject = Some(arg),
            _ => {}
        }
    }
    let subject = subject.unwrap_or(&crate::value::NIL_VALUE);
    json::to_json(subject, &opts)
        .map(Value::str)
        .map_err(RuntimeError::new)
}

fn json_depth_error() -> RuntimeError {
    RuntimeError::new(format!(
        "JSON nesting exceeds {} levels",
        json::MAX_JSON_DEPTH
    ))
}

fn apply_to_json_named(opts: &mut ToJsonOpts, name: &str, val: &Value) {
    match name {
        "pretty" => opts.pretty = val.truthy(),
        "sorted-keys" => opts.sorted_keys = val.truthy(),
        "enums-as-value" => opts.enums_as_value = val.truthy(),
        "spacing" => {
            if let ValueView::Int(n) = val.view() {
                opts.spacing = n.max(0) as usize;
            }
        }
        _ => {}
    }
}

fn native_from_json(args: &[Value], default_immutable: bool) -> Result<Value, RuntimeError> {
    let mut immutable = default_immutable;
    let mut allow_jsonc = false;
    let mut text = String::new();
    let mut have_text = false;
    let mut named = |name: &str, val: &Value| match name {
        "immutable" => immutable = val.truthy(),
        "allow-jsonc" => allow_jsonc = val.truthy(),
        _ => {}
    };
    for arg in args {
        match arg.view() {
            ValueView::Pair(name, val) => named(name, val),
            _ if !have_text => {
                text = arg.to_string_value();
                have_text = true;
            }
            _ => {}
        }
    }
    json::from_json(&text, immutable, allow_jsonc).map_err(|e| match e {
        // JSON::Fast's own `from-json` just `die`s a string on a parse
        // failure, so a plain X::AdHoc is the faithful shape. (The real
        // `JSON::Tiny` throws `X::JSON::Tiny::Invalid` instead — its own
        // vendored source now does that itself, and this provider no longer
        // has to guess which module's error shape the caller wanted.)
        json::FromJsonError::Parse(msg) => RuntimeError::new(msg),
        json::FromJsonError::AdditionalContent {
            parsed,
            parsed_length,
            rest_position,
        } => {
            // Mirror JSON::Fast's X::JSON::AdditionalContent so multi-document
            // consumers can catch it and resume from `.rest-position`.
            let msg = format!(
                "JSON Input contained additional text after the document \
                 (parsed {parsed_length} chars, next non-whitespace lives at {rest_position})"
            );
            let ex = Value::make_exception(
                "X::JSON::AdditionalContent",
                &[
                    ("parsed", parsed),
                    ("parsed-length", Value::int(parsed_length as i64)),
                    ("rest-position", Value::int(rest_position as i64)),
                    ("message", Value::str(msg.clone())),
                ],
            );
            let mut err = RuntimeError::new(msg);
            err.exception = Some(Box::new(ex));
            err
        }
    })
}
