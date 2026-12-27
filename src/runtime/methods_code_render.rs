//! The rendering of a code object, `gist` and `raku` (ADR-12523 slice 7).
//!
//! Rakudo declares `gist` and `raku` on `Routine` (and `raku` on `Block`), not
//! on `Code`. Those owners' rows (`method_table::code_render_rows`, ADR-11276
//! §9.234) call these routines.

use super::*;
use crate::value::signature::{SigHome, make_signature_value, param_defs_to_sig_info};

/// Marks the method object of a method written in Rust. Rakudo's own is the
/// proto of its candidates.
pub(super) const BUILT_IN_METHOD: &str = "__mutsu_built_in_method";

impl Interpreter {
    /// `gist` / `raku` of a `&name` handle on a routine reached through the
    /// registry (`ValueView::Routine`).
    // Cost: O(p) to render a signature of p parameters; a multi dispatcher's
    // proto form is O(c * p) over its c candidates.
    pub(crate) fn routine_handle_render(
        &mut self,
        target: &Value,
        name: &str,
        package: &str,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if matches!(target.view(), ValueView::Routine { is_regex: true, .. })
            && let Some(source) = self
                .types
                .token_declaration_source(package, name)
                .or_else(|| {
                    let defs = self.resolve_token_defs(name)?;
                    super::methods_classhow_method_obj::token_def_source(defs.first()?, name)
                })
        {
            return Some(Ok(Value::str(source)));
        }
        // A `my regex` whose block is over: the handle holds its Regex.
        if let ValueView::Routine {
            is_regex: true,
            captured_regex: Some(regex),
            ..
        } = target.view()
            && let Some(source) = regex.regex_declared_source()
        {
            return Some(Ok(Value::str(source.to_string())));
        }
        if method == "gist" {
            // Rakudo: a Sub handle gists as `&name` and a builtin-method
            // lookup handle (package = owning type) as the bare name.
            let display = super::methods_instance_ops::format_operator_name(name);
            let is_method = !(crate::qualified::is_global_name(package) || package.is_empty());
            if !is_method {
                return Some(Ok(Value::str(format!("&{}", display))));
            }
            return Some(Ok(Value::str(display)));
        }
        if matches!(method, "raku") {
            // A routine with `multi` candidates is its dispatcher, which
            // Rakudo spells as its proto: `proto sub hs (|) {*}`.
            if let Some(raku) = self.dispatcher_raku(package, name) {
                return Some(Ok(Value::str(raku)));
            }
            // For Routine handles, render using the first candidate's signature
            let candidates = self.routine_candidate_subs(package, name);
            let sig_text = if !candidates.is_empty() {
                if let Ok(sig) =
                    self.call_method_with_values(candidates[0].clone(), "signature", Vec::new())
                    && let ValueView::Instance { attributes, .. } = sig.view()
                {
                    attributes
                        .as_map()
                        .get("raku")
                        .map(|v| v.to_string_value().trim_start_matches(':').to_string())
                        .unwrap_or_else(|| "()".to_string())
                } else {
                    "()".to_string()
                }
            } else {
                let (params, param_defs) = self.callable_signature(target);
                let defs = if !param_defs.is_empty() {
                    param_defs
                } else {
                    params
                        .into_iter()
                        .map(|name| ParamDef { spans: Default::default(), trait_host: Default::default(),
                            implicit_invocant: Default::default(),
                            does_target: Default::default(),
                            elems_exposed: Default::default(),
                            elems_slipped: Default::default(),
                            target: Default::default(),
                            type_capture: None,
                            type_capture_smiley: None,
                            name,
                            default: None,
                            multi_invocant: true,
                            required: false,
                            named: false,
                            named_alias: false,
                            slurpy: false,
                            double_slurpy: false,
                            onearg: false,
                            sigilless: false,
                            type_constraint: None,
                            literal_value: None,
                            sub_signature: None,
                            where_constraint: None,
                            traits: Vec::new(),
                            optional_marker: false,
                            outer_sub_signature: None,
                            code_signature: None,
                            is_invocant: false,
                            shape_constraints: None,
                            block_param: false,
                            code: Default::default(),
                            trait_args: Vec::new(),
                        })
                        .collect()
                };
                let info = param_defs_to_sig_info(&defs, None, SigHome::Routine);
                let sig = make_signature_value(info, Some(&*self));
                if let ValueView::Instance { attributes, .. } = sig.view() {
                    attributes
                        .as_map()
                        .get("raku")
                        .map(|v| v.to_string_value().trim_start_matches(':').to_string())
                        .unwrap_or_else(|| "()".to_string())
                } else {
                    "()".to_string()
                }
            };
            // A routine of the setting is a dispatcher, spelled as its proto.
            if candidates.is_empty() {
                return Some(Ok(Value::str(match CORE_ONLY_SUBS.contains(&name) {
                    true if sig_text == "()" => format!("sub {name} {{ #`(Sub|0) ... }}"),
                    true => format!("sub {name} {sig_text} {{ #`(Sub|0) ... }}"),
                    false => format!("proto sub {name} {sig_text} {{*}}"),
                })));
            }
            let (declarator, class) = declarator_and_class(Symbol::intern(name));
            return Some(Ok(Value::str(format!(
                "{declarator} {name} {sig_text} {{ #`({class}|0) ... }}"
            ))));
        }
        None
    }

    /// `.raku` of a method object (`.^lookup`, `.^methods`): its declarator,
    /// name and signature, `method m (C $:: $a, *%_) { #`(Method|1) ... }`. A
    /// dispatcher and a built-in method are spelled as their proto.
    // Cost: O(1), the signature's text is built with the object.
    pub(super) fn method_object_raku(
        class_name: Symbol,
        class: &str,
        attributes: &crate::value::InstanceAttrs,
        id: u64,
    ) -> String {
        let attrs = attributes.as_map();
        let name = attrs.get("name").map(Value::to_string_value).unwrap_or_default();
        let signature = attrs.get("signature").map(signature_text).unwrap_or_default();
        let flag = |key: &str| attrs.get(key).is_some_and(Value::truthy);
        if flag("is_dispatcher") || flag(BUILT_IN_METHOD) {
            return format!("proto method {name} {signature} {{*}}");
        }
        let multi = if flag("multi") { "multi " } else { "" };
        let declarator = if class_name == crate::sym!("Submethod") { "submethod" } else { "method" };
        format!("{multi}{declarator} {name} {signature} {{ #`({class}|{id}) ... }}")
    }

    /// The class a code object reports, with the roles mixed into it:
    /// `Method`, `Method+{Callable[Int]}`.
    // Cost: O(1) amortized.
    pub(super) fn code_class_name(&mut self, target: &Value) -> String {
        self.call_method_with_values(target.clone(), "^name", Vec::new())
            .map(|name| name.to_string_value())
            .unwrap_or_else(|_| "Method".to_string())
    }

    /// `gist` / `raku` of a `Sub` value (a routine, closure or block).
    // Cost: O(p) to render a signature of p parameters; a multi dispatcher's
    // proto form is O(c * p) over its c candidates.
    pub(crate) fn sub_render(
        &mut self,
        target: &Value,
        data: &crate::value::SubData,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        // The dispatcher `&name` of a `multi sub` (a Sub carrying its captured
        // candidates) is spelled as its proto, like the by-name handle above.
        if matches!(method, "raku")
           
            && data.env.contains_key("__mutsu_multi_dispatch_candidates")
            && method_callable_kind(data).is_none()
        {
            // The dispatcher of a scope that is not running (it has ended, or
            // it is a parsed unit's) is spelled as the proto Rakudo generates.
            let raku = self
                .dispatcher_raku(data.package.as_str(), data.name.as_str())
                .unwrap_or_else(|| {
                    Self::proto_raku(data.name.as_str(), &self.proto_signature_value(None))
                });
            return Some(Ok(Value::str(raku)));
        }
        // `.Str` is the `Code.Str` row's routine (`method_table::code`).
        if method == "Str" {
            return self.code_str(target);
        }
        if matches!(method, "raku" | "gist") {
            let sig = self.sub_signature_value(data);
            let sig_text = signature_text(&sig);
            let name = data.name.resolve();
            let id = data.id;
            let is_anon = name.is_empty() || name == "<anon>";
            // Bare/pointy blocks are `Block`s: `-> sig { #`(Block|id) ... }`
            // for gist/Str/raku alike (an anon *sub* is a `Sub` even without
            // a name, so blockness is decided by is_bare_block, not the name).
            if data.is_bare_block {
                // Rakudo writes a Block's signature BARE after the arrow --
                // `-> $a { ... }`, not `-> ($a) { ... }` -- where `.raku` of a
                // Sub keeps the parens (`sub ($a) { ... }`). `sig_text` is the
                // Signature's own gist, which is parenthesized, so strip one
                // layer for this form only.
                let sig_bare = sig_text
                    .strip_prefix('(')
                    .and_then(|s| s.strip_suffix(')'))
                    .unwrap_or(&sig_text);
                return Some(Ok(Value::str(format!(
                    "-> {} {{ #`(Block|{}) ... }}",
                    sig_bare, id
                ))));
            }
            if method == "gist" {
                // Rakudo: a named Sub gists as `&name`; an anonymous sub as
                // `sub { }` (the signature is not shown). A Method/Submethod
                // gists as its BARE name instead (`C.^lookup('m').gist` is
                // `m`) -- reached here by the method-typed closure values that
                // carry the `__mutsu_callable_type` marker rather than being a
                // real method `Instance`, such as the `WHEREFORE` of a
                // `Pod::Block::Declarator`.
                if is_anon {
                    let text = if method_callable_kind(data).is_some() { "" } else { "sub { }" };
                    return Some(Ok(Value::str_from(text)));
                }
                if method_callable_kind(data).is_some() {
                    return Some(Ok(Value::str(name)));
                }
                return Some(Ok(Value::str(format!("&{}", name))));
            }
            if let Some(kind) = method_callable_kind(data) {
                let declarator = if kind == "Submethod" { "submethod" } else { "method" };
                let class = self.code_class_name(target);
                let name = if is_anon { String::new() } else { format!(" {name}") };
                let multi = if data.env.contains_key("__mutsu_is_multi_candidate") { "multi " } else { "" };
                return Some(Ok(Value::str(format!(
                    "{multi}{declarator}{name} {sig_text} {{ #`({class}|{id}) ... }}"
                ))));
            }
            // .raku / .perl — an empty signature is omitted entirely:
            // `sub foo { ... }`, `sub ($x) { ... }`, `sub { ... }`.
            let sig_part = if sig_text == "()" {
                String::new()
            } else {
                format!("{} ", sig_text)
            };
            // With the roles mixed into it: `Sub+{Callable[Int]}` for a sub
            // declared `--> Int`, `Sub+{Routine::Wrapped}` for a wrapped one.
            let class = self.code_class_name(target);
            if is_anon {
                return Some(Ok(Value::str(format!(
                    "sub {sig_part}{{ #`({class}|{id}) ... }}"
                ))));
            }
            // A `multi` candidate (an entry of a dispatcher's `.candidates`)
            // is spelled `multi sub`, as Rakudo does.
            let multi = if data.env.contains_key("__mutsu_is_multi_candidate") {
                "multi "
            } else {
                ""
            };
            let (declarator, _) = declarator_and_class(data.name);
            return Some(Ok(Value::str(format!(
                "{multi}{declarator} {name} {sig_part}{{ #`({class}|{id}) ... }}"
            ))));
        }
        None
    }
}

/// Whether a `Sub` value stands for a method: `Method` or `Submethod`.
// Cost: O(1).
fn method_callable_kind(data: &crate::value::SubData) -> Option<&'static str> {
    match data.env.get("__mutsu_callable_type")?.view() {
        ValueView::Str(kind) => match kind.as_str() {
            "Method" => Some("Method"),
            "Submethod" => Some("Submethod"),
            _ => None,
        },
        _ => None,
    }
}

/// The text of a `Signature` value without its leading `:`.
// Cost: O(1), the text is built with the object.
fn signature_text(signature: &Value) -> String {
    match signature.view() {
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .get("raku")
            .map(|raku| raku.to_string_value().trim_start_matches(':').to_string())
            .unwrap_or_else(|| "()".to_string()),
        _ => "()".to_string(),
    }
}

/// The setting's subs that are declared without a `proto`; every other one is
/// a dispatcher. Read off rakudo 2026.11 with
/// `CORE::.values.grep({ $_ ~~ Routine && !.is_dispatcher })`.
pub(super) const CORE_ONLY_SUBS: &[&str] = &[
    "DEFINITE", "HOW", "REPR", "RUN-MAIN", "VAR", "WHAT", "WHERE", "WHICH", "WHO", "callframe",
    "callsame", "callwith", "circumfix:<:{ }>", "emit", "infix:<=>", "infix:<=~>", "lastcall",
    "leave", "make", "nextcallee", "nextsame", "nextwith", "parse-names", "prefix:<let>",
    "prefix:<temp>", "proceed", "repl", "samewith", "term:<now>", "term:<time>",
];

/// The word a sub's `.raku` declares it with, and its class: an operator is
/// spelled `operator infix:<zz> (...) { #`(Operator|...) ... }`, as in Rakudo.
// Cost: O(1), a per-symbol memo.
pub(super) fn declarator_and_class(name: Symbol) -> (&'static str, &'static str) {
    match crate::value::type_name::routine_type_name(name) {
        "Operator" => ("operator", "Operator"),
        class => ("sub", class),
    }
}
