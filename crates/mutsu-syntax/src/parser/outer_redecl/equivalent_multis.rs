//! Two `multi sub` candidates of one family with equivalent signatures: every
//! call that reaches them is ambiguous, so rakudo worries about each (#24502).
//!
//! Signatures are compared by a key made of what the dispatcher looks at. A
//! parameter it judges at run time (a `where`, a literal, a subset, a coercion)
//! gives none, and neither does a type this unit does not declare: an imported
//! one may be a subset.

use super::{Ctx, ScopeKind};
use crate::ast::parsed::RoutineSpans;
use crate::ast::{ConstantSigil, Expr, ParamDef, Stmt};
use crate::parser::primary::span_text;

/// What a scope knows of one routine name.
#[derive(Default)]
pub(super) struct Family {
    /// A `proto` or an `only` routine: candidates of outer scopes are no part
    /// of the family.
    closed: bool,
    /// Its `proto` is declared here.
    proto: bool,
    candidates: Vec<Candidate>,
}

/// One `multi sub`.
#[derive(Clone)]
struct Candidate {
    line: i64,
    /// Where its name is written.
    at: u32,
    /// Its signature; `None` when it ties with no other.
    key: Option<String>,
    /// How rakudo lists it.
    listed: String,
}

/// The families and the types of one scope.
#[derive(Default)]
pub(super) struct Multis {
    families: std::collections::HashMap<String, Family>,
    /// The key of each type it declares; `None` for one that is judged at run
    /// time.
    types: std::collections::HashMap<String, Option<String>>,
    /// Whether it imports a module.
    imports: bool,
}

/// A worry about the candidate at `at`.
pub(in crate::parser) struct EquivalentMulti {
    pub message: String,
    pub line: i64,
    pub at: u32,
}

impl Ctx {
    /// The scope a declaration written here belongs to.
    // Cost: O(d), d = nested loop headers.
    fn multis(&mut self) -> Option<&mut Multis> {
        self.scopes
            .iter_mut()
            .rev()
            .find(|scope| scope.kind != ScopeKind::Header)
            .map(|scope| &mut scope.multis)
    }

    /// Records the type `name`; `nominal` unless a value has to be looked at to
    /// tell whether it is of the type.
    // Cost: O(|name|).
    pub(super) fn note_multi_type(&mut self, name: &str, nominal: bool) {
        let Some(scope) = self.scopes.last() else {
            return;
        };
        let key = nominal.then(|| format!("{name}#{}", scope.id));
        if let Some(multis) = self.multis() {
            multis.types.insert(name.to_string(), key);
        }
    }

    /// Records the other name `constant T = Int` gives a type.
    // Cost: O(n·d), n = length of the names, d = lexical scope depth.
    pub(super) fn note_multi_type_constant(&mut self, stmt: &Stmt) {
        let Stmt::VarDecl {
            name,
            expr,
            constant: Some(ConstantSigil::Term),
            ..
        } = stmt
        else {
            return;
        };
        let value = match expr {
            Expr::Spelled(spelled) => &spelled.expr,
            expr => expr,
        };
        let key = match value.peel_parens() {
            Expr::BareWord(value) => self.type_key(value),
            _ => None,
        };
        let name = name.trim_start_matches('\\').to_string();
        if let Some(multis) = self.multis() {
            multis.types.insert(name, key);
        }
    }

    /// Records a `proto` or an `only` routine.
    // Cost: O(|name|).
    pub(super) fn note_family_head(&mut self, name: &str, proto: bool) {
        if let Some(multis) = self.multis() {
            let family = multis.families.entry(name.to_string()).or_default();
            family.closed = true;
            family.proto |= proto;
        }
    }

    /// Records that the scope imports `module`, which may export a `proto`. A
    /// pragma exports nothing.
    // Cost: O(1).
    pub(super) fn note_import(&mut self, module: &str) {
        if let Some(multis) = self.multis() {
            multis.imports |= module.starts_with(char::is_uppercase);
        }
    }

    /// `our multi sub` adds a candidate to the `proto` of its own scope, and
    /// without one there is nothing the package could hold.
    // Cost: O(|name|).
    pub(super) fn check_our_multi(&mut self, name: &str) {
        let may_have_proto = self.multis().is_none_or(|multis| {
            multis.imports || multis.families.get(name).is_some_and(|family| family.proto)
        });
        if !may_have_proto && self.found.is_none() {
            self.found = Some(super::ScopeDiagnostic::OurMulti(self.line));
        }
    }

    /// Records the `multi sub` `stmt`.
    // Cost: O(s·d), s = size of the declaration, d = lexical scope depth.
    pub(super) fn note_multi(&mut self, stmt: &Stmt) {
        let Stmt::SubDecl {
            name,
            name_expr: None,
            param_defs,
            return_type,
            signature_alternates,
            body,
            custom_traits,
            spans: Some(spans),
            ..
        } = stmt
        else {
            return;
        };
        let name = name.resolve();
        let at = spans.name.from;
        let judged = signature_alternates.is_empty()
            && !custom_traits.iter().any(|(name, _)| name == "default");
        let returns = return_type.as_deref().unwrap_or("Mu");
        let key = judged
            .then(|| self.signature_key(param_defs))
            .flatten()
            .map(|key| {
                let implicit = implicit_key(spans, body);
                let returns = self
                    .type_key(returns)
                    .unwrap_or_else(|| returns.to_string());
                format!("{key}{implicit} --> {returns}")
            });
        let candidate = Candidate {
            line: self.line,
            at,
            key,
            listed: listed(&name, spans, return_type.as_deref()),
        };
        if let Some(multis) = self.multis() {
            let family = multis.families.entry(name).or_default();
            // A declaration the walk meets twice (a `BEGIN` beside its replay).
            if !family.candidates.iter().any(|known| known.at == at) {
                family.candidates.push(candidate);
            }
        }
    }

    /// The innermost scope ends: worry about its candidates that tie, with one
    /// another or with one of the same family further out.
    // Cost: O(m² + m·d) string comparisons, m = candidates of a family, d =
    // lexical scope depth; O(1) for a scope without one.
    pub(super) fn settle_multis(&mut self) {
        let Some((scope, outer)) = self.scopes.split_last() else {
            return;
        };
        for (name, family) in &scope.multis.families {
            let mut visible: Vec<&Candidate> = Vec::new();
            if !family.closed {
                for scope in outer.iter().rev() {
                    let Some(family) = scope.multis.families.get(name) else {
                        continue;
                    };
                    visible.splice(0..0, &family.candidates);
                    if family.closed {
                        break;
                    }
                }
            }
            visible.extend(&family.candidates);
            for candidate in family.candidates.iter().filter(|c| c.key.is_some()) {
                let ties = visible
                    .iter()
                    .filter(|other| other.at != candidate.at && other.key == candidate.key);
                let mut message = format!(
                    "Redeclaration of multi sub '{name}' with equivalent signatures would lead to\n\
                     ambiguous dispatch:"
                );
                // rakudo reports the list again as each tie joins it.
                for other in ties {
                    message.push_str("\n\t");
                    message.push_str(&other.listed);
                    self.equivalent_multis.push(EquivalentMulti {
                        message: message.clone(),
                        line: candidate.line,
                        at: candidate.at,
                    });
                }
            }
        }
    }

    /// The parameters `params` as the dispatcher compares them.
    // Cost: O(p·d), p = size of the parameters, d = lexical scope depth.
    fn signature_key(&self, params: &[ParamDef]) -> Option<String> {
        let mut positional = Vec::new();
        let mut named = Vec::new();
        for param in params {
            if param.named {
                named.push(self.named_key(param)?);
            } else {
                positional.push(self.param_key(param)?);
            }
        }
        // Named parameters have no order.
        named.sort();
        positional.append(&mut named);
        Some(positional.join(", "))
    }

    /// A named parameter: all its names, and the variable's own key.
    // Cost: as `signature_key`.
    fn named_key(&self, param: &ParamDef) -> Option<String> {
        let required = if param.required { "!" } else { "" };
        let mut names = Vec::new();
        let mut target = param;
        // `Int :degree(:$d)` has its type outside.
        let mut types = String::new();
        loop {
            names.push(target.name.trim_start_matches([':', '$', '@', '%', '&']));
            match target.sub_signature.as_deref() {
                Some([inner]) if target.named_alias => {
                    if param_is_judged_late(target) {
                        return None;
                    }
                    if let Some(written) = &target.type_constraint {
                        types.push_str(&self.type_key(written)?);
                    }
                    target = inner;
                    if !target.named {
                        break;
                    }
                }
                _ => break,
            }
        }
        names.sort_unstable();
        Some(format!(
            "{types}:{}{required}({})",
            names.join(":"),
            self.param_key(target)?
        ))
    }

    /// A parameter without its name.
    // Cost: as `signature_key`.
    fn param_key(&self, param: &ParamDef) -> Option<String> {
        if param_is_judged_late(param) {
            return None;
        }
        let quantifier = match (param.slurpy, param.sigilless, param.onearg) {
            (true, true, false) => "|",
            (true, ..) => "*",
            _ if param.double_slurpy || param.onearg => "*",
            _ => "",
        };
        let sigil = match param.name.chars().next() {
            _ if quantifier == "|" => "",
            Some('@') => "Positional",
            Some('%') => "Associative",
            Some('&') => "Callable",
            // `+a` is `+@a`.
            _ if quantifier == "*" => "Positional",
            _ => "",
        };
        let written = param.type_constraint.as_deref();
        let nominal = match (sigil, written) {
            ("", written) => self.type_key(written.unwrap_or("Any"))?,
            (sigil, None) => sigil.to_string(),
            (sigil, Some(written)) => format!("{sigil}[{}]", self.type_key(written)?),
        };
        let optional = !param.named && (param.optional_marker || param.default.is_some());
        let mut key = format!("{quantifier}{nominal}");
        if optional {
            key.push('?');
        }
        if param.traits.iter().any(|name| name == "rw") {
            key.push_str(" is rw");
        }
        if param.has_trait("item") && !param.is_variadic() {
            key.push_str(" is item");
        }
        if !param.multi_invocant {
            key.push_str(" ;;");
        }
        if let Some(sub) = &param.sub_signature {
            key.push_str(&format!(" ({})", self.signature_key(sub)?));
        }
        if let Some((params, returns)) = &param.code_signature {
            let returns = self.type_key(returns.as_deref().unwrap_or("Mu"))?;
            key.push_str(&format!(
                " :({} --> {returns})",
                self.signature_key(params)?
            ));
        }
        Some(key)
    }

    /// The type written as `written`, told apart from another one of the same
    /// name; `None` when a value has to be looked at, or the unit does not say
    /// what it is.
    // Cost: O(n·d), n = length of the name, d = lexical scope depth.
    fn type_key(&self, written: &str) -> Option<String> {
        let written = written.trim();
        if let Some(base) = written.strip_suffix(":_") {
            return self.type_key(base);
        }
        for smiley in [":D", ":U"] {
            if let Some(base) = written.strip_suffix(smiley) {
                return Some(format!("{}{smiley}", self.type_key(base)?));
            }
        }
        if written.contains(['(', '{', '"', '\'']) {
            return None;
        }
        if let Some((base, args)) = written.split_once('[') {
            let args = args.strip_suffix(']')?;
            // A nested list of several types would need its brackets matched.
            if args.contains('[') && args.contains(',') {
                return None;
            }
            let args = args
                .split(',')
                .map(|arg| self.type_key(arg))
                .collect::<Option<Vec<_>>>()?;
            return Some(format!("{}[{}]", self.type_key(base)?, args.join(",")));
        }
        // `buf8` is `Buf[uint8]`.
        if let Some(alias) = crate::known_types::buf_type_alias(written) {
            return self.type_key(alias);
        }
        for scope in self.scopes.iter().rev() {
            if let Some(key) = scope.multis.types.get(written) {
                return key.clone();
            }
        }
        let core = written != "UInt" && crate::ast::core_named_type::is_core_type_name(written);
        core.then(|| written.to_string())
    }
}

/// Whether the dispatcher has to run code or look at a value to judge `param`,
/// or something may have changed what it takes.
// Cost: O(t), t = traits of the parameter.
fn param_is_judged_late(param: &ParamDef) -> bool {
    param.where_constraint.is_some()
        || param.literal_value.is_some()
        || param.shape_constraints.is_some()
        || param.outer_sub_signature.is_some()
        || !param.traits.iter().all(|name| {
            matches!(
                name.as_str(),
                "copy" | "rw" | "raw" | "readonly" | "item" | "onearg"
            )
        })
}

/// The parameters a routine without a signature takes for what its body reads.
// Cost: O(n log n), n = size of the body.
fn implicit_key(spans: &RoutineSpans, body: &[Stmt]) -> String {
    if spans.signature.is_some() {
        return String::new();
    }
    let mut reads = crate::ast::collect_unattached_placeholders(body);
    reads.sort();
    reads
        .iter()
        .map(|read| match read.split_once('^') {
            // The name of a positional one is no part of the signature.
            Some((sigil, _)) => format!("{sigil}^ "),
            None => format!("{read} "),
        })
        .collect()
}

/// The candidate as rakudo lists it: `multi sub f (Int $x) { #`(Sub|7) ... }`.
// Cost: O(n), n = length of the signature.
fn listed(name: &str, spans: &RoutineSpans, returns: Option<&str>) -> String {
    let params = span_text::span_text(spans.signature).unwrap_or_default();
    let params = params.split_whitespace().collect::<Vec<_>>().join(" ");
    let signature = match returns {
        Some(returns) => format!(" ({params} --> {returns})"),
        None if params.is_empty() => String::new(),
        None => format!(" ({params})"),
    };
    format!(
        "multi sub {name}{signature} {{ #`(Sub|{}) ... }}",
        spans.name.from
    )
}
