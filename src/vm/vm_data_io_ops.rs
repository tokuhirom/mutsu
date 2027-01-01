//! say/note/put/print output ops and their rendering helpers,
//! split from `vm_data_ops` (§7-8 file split).
use super::*;
use crate::value::RuntimeError;

/// Returns true if the value may have a custom `.gist`/`.Str` method that
/// requires interpreter method dispatch.  For all other (primitive) types
/// we can use the fast `gist_value()` / `to_string_value()` paths directly.
fn needs_method_dispatch(v: &Value) -> bool {
    match v.view() {
        // A `ContainerRef` is a container, not a type: what it holds decides
        // how the value renders. Rendering asks the pure `gist_value` path
        // otherwise, which prints an `Instance` as the bare `TypeName()`
        // placeholder and never reaches the user's `method gist`/`method Str`
        // (`sub f(\x) is raw { x }; say f($obj)` printed `Thing()`).
        ValueView::ContainerRef(_) | ValueView::ContainerView(_) => true,
        // `for $seq { print $_ }` binds the itemized Seq (#24074).
        // `my @b := $obj` holds the item `$obj` is.
        ValueView::Scalar(inner)
            if inner.is_seq_value()
                || inner.is_range()
                || matches!(inner.view(), ValueView::Instance { .. }) =>
        {
            needs_method_dispatch(inner)
        }
        ValueView::Instance { .. }
        | ValueView::CustomType { .. }
        | ValueView::CustomTypeInstance(_)
        | ValueView::Mixin(..)
        | ValueView::Proxy { .. }
        | ValueView::Junction { .. } => true,
        // Type objects may carry a user-defined `method gist`/`method Str`
        // (callable on the type object itself), so route them through method
        // dispatch; `render_gist_value`/`render_str_value` fall back to the
        // default `(TypeName)` rendering when no such method exists.
        ValueView::Package(..) => true,
        // A quant hash with an object element renders it through the element's
        // own `gist`/`Str` (`quanthash_element_stringify.rs`).
        ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
            crate::Interpreter::quanthash_needs_element_dispatch(v)
        }
        // A LazyList (gather/take, infinite sequence, lazy map/grep pipeline)
        // must be rendered via `.gist`/`.Str` method dispatch: an eager gather
        // is forced to its elements, while a genuinely lazy/infinite one
        // renders as raku's placeholder (`(...)` / `...`). The pure
        // `gist_value`/`to_str_context` fast paths would print the bare type
        // name "LazyList" instead.
        ValueView::LazyList(..) => true,
        // A Range with an object endpoint gists it through its `.raku`
        // (#20925), a Capture every object it holds.
        ValueView::GenericRange { .. } | ValueView::Capture { .. } => {
            crate::runtime::container_needs_raku_dispatch(v)
        }
        // Sub/Routine gist is not the same as their stringification: a named
        // routine gists as `&name` while `.Str` remains the bare name. Route
        // these through the native `.gist` dispatch instead of the fast
        // string-value fallback used by the output op.
        ValueView::Sub(..) | ValueView::WeakSub(..) | ValueView::Routine { .. } => true,
        // A Seq whose source is still to be pulled (`Seq.new($iterator)`, an
        // `IO::Handle.lines` read) holds no elements yet, so the pure renderer
        // would print `()`; `.gist` dispatch pulls it first (#10845).
        ValueView::Seq(body) if body.has_deferred_source() && !body.gists_as_lazy_placeholder() => {
            true
        }
        // A collection whose gist embeds an element's gist must be rendered via
        // method dispatch when any element needs it (e.g. an instance/type-object
        // with a custom `method gist`), so the per-element gist is honored.
        ValueView::Array(..)
        | ValueView::Seq(..)
        | ValueView::HyperSeq(..)
        | ValueView::RaceSeq(..)
        | ValueView::Slip(..)
        | ValueView::Hash(..)
        | ValueView::Pair(..)
        | ValueView::ValuePair(..) => {
            // One visited set for the whole walk (see
            // `element_needs_method_dispatch_seen`): the receiver itself is not
            // an element, so start below it at depth 0.
            let mut seen = std::collections::HashSet::new();
            if let Some(id) = match v.view() {
                ValueView::Array(data, _) => Some(crate::gc::Gc::as_ptr(&data) as usize),
                ValueView::Hash(data) => Some(crate::gc::Gc::as_ptr(&data) as usize),
                _ => None,
            } {
                seen.insert(id);
            }
            let mut probe = |e: &Value| element_needs_method_dispatch_seen(e, &mut seen, 0);
            match v.view() {
                ValueView::Array(items, _) => items.iter().any(&mut probe),
                ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
                    items.iter().any(&mut probe)
                }
                ValueView::Slip(items) => items.iter().any(&mut probe),
                ValueView::Hash(map) => map.values().any(&mut probe),
                ValueView::Pair(_, val) => probe(val),
                ValueView::ValuePair(k, val) => probe(k) || probe(val),
                _ => false,
            }
        }
        _ => false,
    }
}

/// Whether a *collection element* must be rendered via method dispatch.
///
/// `seen` holds every `Gc`-backed container already walked — not just the
/// ancestors — so a circular structure (`my @c; @c = 42, @c`) terminates and a
/// graph with two cyclic edges is not re-walked once per path reaching it.
/// Without it `say @c` recursed here, in the probe, until the process aborted on
/// a stack overflow. Same discipline as the `.raku` twin,
/// `contains_dispatch_leaf_seen` in `runtime::methods_raku_dispatch`.
fn element_needs_method_dispatch_seen(
    v: &Value,
    seen: &mut std::collections::HashSet<usize>,
    depth: usize,
) -> bool {
    const MAX_DEPTH: usize = 256;
    if depth > MAX_DEPTH {
        return false;
    }
    if matches!(
        v.view(),
        ValueView::Instance { .. }
            | ValueView::CustomType { .. }
            | ValueView::CustomTypeInstance(_)
            | ValueView::Mixin(..)
            | ValueView::Package(..)
            | ValueView::Sub(..)
            | ValueView::WeakSub(..)
            | ValueView::Routine { .. }
    ) {
        return true;
    }
    if matches!(v.view(), ValueView::Capture { .. }) {
        return crate::runtime::container_needs_raku_dispatch(v);
    }
    let id = match v.view() {
        ValueView::Array(data, _) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        ValueView::Hash(data) => Some(crate::gc::Gc::as_ptr(&data) as usize),
        _ => None,
    };
    if let Some(id) = id
        && !seen.insert(id)
    {
        return false;
    }
    // A container is transparent to rendering, exactly as the top-level
    // `needs_method_dispatch` arm says — but an ELEMENT cell must be looked
    // THROUGH rather than answered `true` outright, so an ordinary cell of
    // Ints keeps the pure fast path. Without these two arms every element
    // producer that hands out live cells (`.values`, `.pairs`, `.kv`, `.Seq`,
    // `.sort` — `Value::seq_element_containers` in `vm_element_producers.rs`)
    // reported "no dispatch needed" for a collection of objects, and the
    // whole collection rendered through the pure path: `say @a.values` printed
    // `(F() F())` instead of running the class's own `method gist`, while the
    // same elements gisted correctly through `@a` itself or through an
    // explicit `.gist`. The `.raku` twin named above already looks through
    // both (GH #8134).
    if let ValueView::Scalar(inner) = v.view() {
        return element_needs_method_dispatch_seen(inner, seen, depth + 1);
    }
    if let ValueView::ContainerRef(cell) = v.view() {
        let inner = cell.load();
        return element_needs_method_dispatch_seen(&inner, seen, depth + 1);
    }
    if let ValueView::ContainerView(_) = v.view() {
        let inner = v.deref_container();
        return element_needs_method_dispatch_seen(&inner, seen, depth + 1);
    }
    let mut probe = |e: &Value| element_needs_method_dispatch_seen(e, seen, depth + 1);
    match v.view() {
        ValueView::Array(items, _) => items.iter().any(&mut probe),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            items.iter().any(&mut probe)
        }
        ValueView::Slip(items) => items.iter().any(&mut probe),
        ValueView::Hash(map) => map.values().any(&mut probe),
        ValueView::Junction { values, .. } => values.iter().any(&mut probe),
        ValueView::Pair(_, val) => probe(val),
        ValueView::ValuePair(k, val) => probe(k) || probe(val),
        // A Range element gists its endpoints: an object endpoint
        // (`0..^$real-object`) needs dispatch for it.
        ValueView::GenericRange { start, end, .. } => {
            let (start, end) = v.range_shown_ends((start, end));
            probe(start) || probe(end)
        }
        // A finite lazy list (`$supply.list`) shows what was pulled.
        ValueView::LazyList(list) => list
            .pulled_for_gist(crate::runtime::utils::GIST_ELEM_CAP)
            .iter()
            .flatten()
            .any(&mut probe),
        _ => false,
    }
}

/// `say`/`put`/`print`/`note` on an *unhandled* Failure throws its wrapped
/// exception: raku explodes a Failure as soon as `.gist`/`.Str` is called on
/// it (`say 1.0000001 ** 10**90000` dies with X::Numeric::Overflow,
/// A01-limits/overflow.t). A handled Failure renders normally.
fn check_unhandled_failure(v: &Value) -> Result<(), RuntimeError> {
    crate::runtime::Interpreter::unhandled_failure_error(v)
}

/// Throw X::Numeric::DivideByZero when `v` is, or (inside a plain aggregate)
/// holds, a zero-denominator Rational: Raku defers the error until the value is
/// stringified, and `say {a => 1/0}` stringifies the element (GH #9608).
fn check_rat_divide_by_zero(v: &Value) -> Result<(), RuntimeError> {
    match runtime::zero_denominator_rational_error(v) {
        Some(err) => Err(err),
        None => Ok(()),
    }
}

/// Which of the four output routines.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum OutputKind {
    Say,
    Put,
    Print,
    Note,
}

impl OutputKind {
    /// The routine a name spells, if it is one of the four.
    pub(crate) fn from_name(name: &str) -> Option<Self> {
        Some(match name {
            "say" => OutputKind::Say,
            "put" => OutputKind::Put,
            "print" => OutputKind::Print,
            "note" => OutputKind::Note,
            _ => return None,
        })
    }

    /// The routine's name, as `from_name` reads it.
    pub(crate) fn name(self) -> &'static str {
        match self {
            OutputKind::Say => "say",
            OutputKind::Put => "put",
            OutputKind::Print => "print",
            OutputKind::Note => "note",
        }
    }

    fn handle(self) -> &'static str {
        if self == OutputKind::Note {
            "$*ERR"
        } else {
            "$*OUT"
        }
    }

    fn appends_newline(self) -> bool {
        self != OutputKind::Print
    }

    fn renders_gist(self) -> bool {
        matches!(self, OutputKind::Say | OutputKind::Note)
    }
}

impl Interpreter {
    /// The four output opcodes: pop `n` arguments and hand them to
    /// [`Interpreter::render_output`].
    // Cost: as `render_output`.
    pub(super) fn exec_output_op(&mut self, kind: OutputKind, n: u32) -> Result<(), RuntimeError> {
        let start = self.stack.len() - n as usize;
        let mut values: Vec<Value> = self.stack.drain(start..).collect();
        // `&say.wrap: { ... }` (Dawa's tests capture `put` this way): a wrapped
        // output routine runs its wrapper, as the by-name call does. The wrapper
        // reaches the real renderer through `callsame`, which does not come back
        // through this opcode.
        if self.dispatch.any_routine_wrapped()
            && let Some(wrapped) = self.wrapped_sub_for_call_mut(kind.name())
        {
            for value in &mut values {
                *value = std::mem::replace(value, Value::NIL).into_deref();
            }
            self.vm_call_sub_value(wrapped, values)?;
            return Ok(());
        }
        self.render_output(kind, values)
    }

    /// `say`, `put`, `print` and `note`: the one renderer behind every form --
    /// the opcodes, the routine form (`&say(...)`, `my &s = &say; s(...)`) and
    /// anything else that reaches `builtin_print`. They used to be five
    /// bodies applying different subsets of the checks below, so `note 1/0`
    /// and `&put(1/0)` printed `Inf` where every other form died (#9449).
    ///
    /// Every argument, for every kind: Proxies anywhere inside it are FETCHed
    /// (ADR-0040 §9.2), a zero-denominator Rational dies, and an unhandled
    /// Failure throws, because rendering it calls `.gist`/`.Str` on it. `say`
    /// and `note` then render `.gist`; `put` and `print` render `.Str`, which
    /// warns on `Nil` and on a `Regex` and threads a Junction. `put` of a lone
    /// Junction prints one line per eigenstate.
    // Cost: O(t) per argument, t = rendered size: for `say`/`note` the gist head
    // of a list (at most 100 elements per level, see `gist_head`); for
    // `put`/`print` the whole aggregate (`.Str` renders every element).
    pub(crate) fn render_output(
        &mut self,
        kind: OutputKind,
        values: Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let values = flatten_slip_args(values);
        if kind == OutputKind::Note && values.is_empty() {
            return self.write_to_named_handle("$*ERR", "Noted", true);
        }
        if !kind.renders_gist() {
            refuse_joined_junction(&values)?;
        }
        // A lone Junction argument to `put` autothreads: each eigenstate is
        // put on its own line (`put 1|2` => "1\n2\n").
        if kind == OutputKind::Put
            && values.len() == 1
            && matches!(values[0].view(), ValueView::Junction { .. })
        {
            let v = self.read_for_output(kind, &values[0])?;
            let v = self.auto_fetch_proxy(&v)?;
            check_rat_divide_by_zero(&v)?;
            let mut lines = Vec::new();
            self.collect_put_lines(&v, &mut lines)?;
            for line in &lines {
                self.write_to_named_handle("$*OUT", line, true)?;
            }
            return Ok(());
        }
        // Slice F: a user `.gist`/`.Str` closure run below can mutate a
        // captured-outer caller lexical (`say $x but role { method gist
        // {$seen=1} }`). Capture the caller frame's code before any dispatch
        // clobbers `current_code`, and reconcile after.
        let caller_code = self.current_code;
        let mut content = String::new();
        for v in &values {
            let v = &self.read_for_output(kind, v)?;
            // `say`/`note` render only the gist head of a long list, so only
            // that head is FETCHed, checked and walked below.
            let v = if kind.renders_gist() {
                runtime::gist_head(v)
            } else {
                v.clone()
            };
            let v = self.resolve_proxies_in_value(&v)?;
            check_rat_divide_by_zero(&v)?;
            check_unhandled_failure(&v)?;
            // `NQPMu` (the bootstrap type of an unbound `my ::T $x`) carries no
            // `Mu` methods: rendering it asks for a `.gist`/`.Str` it lacks.
            if matches!(v.view(), ValueView::Package(name) if name == crate::sym!("NQPMu")) {
                let method = if kind.renders_gist() { "gist" } else { "Str" };
                return Err(
                    crate::runtime::methods_signature_errors::make_method_not_found_error(
                        method, "NQPMu", false,
                    ),
                );
            }
            if kind.renders_gist() {
                // Resolve bound-element sentinels inside arrays before gist.
                let v = self.resolve_bound_array_elements(v);
                if let Some(text) = self.wrapped_rendering(&v, crate::symbol::wk::gist()) {
                    content.push_str(&text?);
                } else if needs_method_dispatch(&v) {
                    content.push_str(&self.render_gist_value(&v)?);
                } else {
                    content.push_str(&runtime::gist_value(&v));
                }
            } else {
                self.collect_str_threaded(&v, &mut content)?;
            }
        }
        self.reconcile_caller_after_internal_dispatch(caller_code);
        self.write_to_named_handle(kind.handle(), &content, kind.appends_newline())
    }

    /// The argument `value` of an output routine, read as far as `kind` renders
    /// it. The arguments are read and rendered one after another: what the
    /// rendering of one leaves in a variable shows in the next (a variable
    /// comes as its container, `OpCode::KeepLocalCell`).
    // Cost: O(1) for a settled value, else pulling what is rendered of it.
    fn read_for_output(&mut self, kind: OutputKind, value: &Value) -> Result<Value, RuntimeError> {
        let mut value = value.clone().into_deref();
        // Other threads may restructure what is rendered (ADR-0068).
        if let Some(copy) = crate::value::container_tree::rendered_copy(&value, kind.renders_gist())
        {
            value = copy;
        }
        // ADR-0058: rendering reads elements through pure code, so a
        // still-deferred `.map` Seq must run its callback first.
        // What a Pair holds is read below, as far as its gist shows it.
        let pair = matches!(value.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
        if !(pair && kind.renders_gist()) {
            self.reify_map_grep_seq_args(std::slice::from_ref(&value))?;
        }
        self.read_hyper_seq(&value, crate::value::HyperRead::Cache)?;
        if kind.renders_gist()
            && let Some(head) = self.gist_prefix(&value)?
        {
            value = head;
        }
        self.reify_gather_seq(&value)?;
        self.reify_nested_for_rendering(&value, kind.renders_gist())?;
        // A Seq over a user iterator that reports `is-lazy` renders as
        // `(...)` rather than being pulled forever.
        if kind.renders_gist()
            && let ValueView::Seq(body) = value.view()
        {
            self.resolve_seq_iterator_laziness(&body)?;
        }
        Ok(value)
    }

    /// Recursively collect put lines from a value, threading through Junctions.
    pub(crate) fn collect_put_lines(
        &mut self,
        v: &Value,
        lines: &mut Vec<String>,
    ) -> Result<(), RuntimeError> {
        // A Range with a `Real`-object endpoint renders its elements.
        if Self::is_object_endpoint_range(v) {
            let expanded = self.object_endpoint_range_for_str(v.clone())?;
            if !Self::is_object_endpoint_range(&expanded) {
                return self.collect_put_lines(&expanded, lines);
            }
        }
        match v.view() {
            ValueView::Junction { values, .. } => {
                for elem in values.iter() {
                    self.collect_put_lines(elem, lines)?;
                }
            }
            _ if needs_method_dispatch(v) => {
                lines.push(loan_env!(self, render_str_value_checked(v))?);
            }
            _ => {
                lines.push(v.to_str_context());
            }
        }
        Ok(())
    }

    /// Recursively collect .Str output from a value, threading through Junctions.
    pub(crate) fn collect_str_threaded(
        &mut self,
        v: &Value,
        out: &mut String,
    ) -> Result<(), RuntimeError> {
        self.reify_gather_seq(v)?;
        // A Range with a `Real`-object endpoint renders its elements.
        if Self::is_object_endpoint_range(v) {
            let expanded = self.object_endpoint_range_for_str(v.clone())?;
            if !Self::is_object_endpoint_range(&expanded) {
                return self.collect_str_threaded(&expanded, out);
            }
        }
        if let Some(text) = self.wrapped_rendering(v, crate::sym!("Str")) {
            out.push_str(&text?);
            return Ok(());
        }
        match v.view() {
            ValueView::Nil => {
                // `print Nil` stringifies via `.Str`, which warns ("Use of Nil
                // in string context") and resumes with the empty string. (`say`
                // uses `.gist` and renders "Nil" without a warning.)
                let resumed = self.raise_resumable_warning(
                    "Use of Nil in string context",
                    Value::str(String::new()),
                )?;
                out.push_str(&resumed.to_string_value());
            }
            // `print`/`put` stringify via `.Str`, so a `Regex` warns and
            // contributes nothing -- see `regex_str_coercion`. (`say` uses
            // `.gist` and renders the source text with no warning.)
            _ if Self::is_regex_like_value(v) && !self.types.mixin_composes_method(v, "Str") => {
                let coerced = self
                    .regex_str_coercion(v)
                    .expect("the guard asks what `regex_str_coercion` asks")?;
                out.push_str(&coerced.to_string_value());
            }
            ValueView::Junction { values, .. } => {
                for elem in values.iter() {
                    self.collect_str_threaded(elem, out)?;
                }
            }
            _ if needs_method_dispatch(v) => {
                out.push_str(&loan_env!(self, render_str_value_checked(v))?);
            }
            _ => {
                out.push_str(&v.to_str_context());
            }
        }
        Ok(())
    }
}

/// Flatten top-level `Slip` arguments into the surrounding argument list.
/// A `|(...)` slip passed to a list operator (say/put/print/note) spreads its
/// elements as individual arguments, exactly like the parenthesized-call path.
fn flatten_slip_args(values: Vec<Value>) -> Vec<Value> {
    if !values
        .iter()
        .any(|v| matches!(v.view(), ValueView::Slip(_)))
    {
        return values
            .into_iter()
            .filter(|value| !value.is_string_pair_value())
            .collect();
    }
    let mut out = Vec::with_capacity(values.len());
    for v in values {
        match v.view() {
            ValueView::Slip(items) => out.extend(items.iter().cloned()),
            _ => out.push(v),
        }
    }
    out.into_iter()
        .filter(|value| !value.is_string_pair_value())
        .collect()
}

/// Several arguments of `print`/`put` are joined as native strings, which a
/// Junction among them is not; only a lone one autothreads.
// Cost: O(a), a = arguments.
pub(crate) fn refuse_joined_junction(values: &[Value]) -> Result<(), RuntimeError> {
    let refused = values.len() > 1
        && values
            .iter()
            .any(|v| matches!(v.deref_container().view(), ValueView::Junction { .. }));
    if refused {
        return Err(RuntimeError::new(
            "This type cannot unbox to a native string: P6opaque, Junction",
        ));
    }
    Ok(())
}
