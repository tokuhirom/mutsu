//! The rendering of a code object, `gist` and `raku` (ADR-12523 slice 7).
//!
//! Rakudo declares `gist` and `raku` on `Routine` (and `raku` on `Block`), not
//! on `Code`. Those owners' rows (`method_table::code_render_rows`, ADR-11276
//! §9.234) call these routines.

use super::*;
use crate::value::signature::{SigHome, make_signature_value, param_defs_to_sig_info};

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
            // TODO: Rakudo renders a builtin routine's .raku as its proto
            // (`proto sub say (|) {*}`); mutsu has no real protos for
            // builtins, so the long candidate-signature form remains.
            // For Routine handles, render using the first candidate's signature
            let candidates = self.routine_candidate_subs(package, name);
            let sig_gist = if !candidates.is_empty() {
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
            let (declarator, class) = declarator_and_class(Symbol::intern(name));
            return Some(Ok(Value::str(format!(
                "{declarator} {name} {sig_gist} {{ #`({class}|0) ... }}"
            ))));
        }
        None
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
            && !matches!(
                data.env.get("__mutsu_callable_type").map(Value::view),
                Some(ValueView::Str(kind)) if matches!(kind.as_str(), "Method" | "Submethod")
            )
            && let Some(raku) = self.dispatcher_raku(data.package.as_str(), data.name.as_str())
        {
            return Some(Ok(Value::str(raku)));
        }
        // `.Str` is the `Code.Str` row's routine (`method_table::code`).
        if method == "Str" {
            return self.code_str(target);
        }
        if matches!(method, "raku" | "gist") {
            let sig = self.sub_signature_value(data);
            let sig_text = if let ValueView::Instance { attributes, .. } = sig.view() {
                attributes
                    .as_map()
                    .get("raku")
                    .map(|v| v.to_string_value().trim_start_matches(':').to_string())
                    .unwrap_or_else(|| "()".to_string())
            } else {
                "()".to_string()
            };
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
                    return Some(Ok(Value::str_from("sub { }")));
                }
                if matches!(
                    data.env.get("__mutsu_callable_type").map(Value::view),
                    Some(ValueView::Str(kind)) if matches!(kind.as_str(), "Method" | "Submethod")
                ) {
                    return Some(Ok(Value::str(name)));
                }
                return Some(Ok(Value::str(format!("&{}", name))));
            }
            // .raku / .perl — an empty signature is omitted entirely:
            // `sub foo { ... }`, `sub ($x) { ... }`, `sub { ... }`.
            let sig_part = if sig_text == "()" {
                String::new()
            } else {
                format!("{} ", sig_text)
            };
            // A method's value (`my method m`, `method { }`) says so.
            let method_kind = match data.env.get("__mutsu_callable_type").map(Value::view) {
                Some(ValueView::Str(kind)) if kind.as_str() == "Method" => {
                    Some(("method", "Method"))
                }
                Some(ValueView::Str(kind)) if kind.as_str() == "Submethod" => {
                    Some(("submethod", "Submethod"))
                }
                _ => None,
            };
            if is_anon {
                let (declarator, class) = method_kind.unwrap_or(("sub", "Sub"));
                return Some(Ok(Value::str(format!(
                    "{declarator} {sig_part}{{ #`({class}|{id}) ... }}"
                ))));
            }
            // A `multi` candidate (an entry of a dispatcher's `.candidates`)
            // is spelled `multi sub`, as Rakudo does.
            let multi = if data.env.contains_key("__mutsu_is_multi_candidate") {
                "multi "
            } else {
                ""
            };
            let (declarator, class) =
                method_kind.unwrap_or_else(|| declarator_and_class(data.name));
            return Some(Ok(Value::str(format!(
                "{multi}{declarator} {name} {sig_part}{{ #`({class}|{id}) ... }}"
            ))));
        }
        None
    }
}

/// The word a sub's `.raku` declares it with, and its class: an operator is
/// spelled `operator infix:<zz> (...) { #`(Operator|...) ... }`, as in Rakudo.
// Cost: O(1), a per-symbol memo.
pub(super) fn declarator_and_class(name: Symbol) -> (&'static str, &'static str) {
    match crate::value::type_name::routine_type_name(name) {
        "Operator" => ("operator", "Operator"),
        class => ("sub", class),
    }
}
