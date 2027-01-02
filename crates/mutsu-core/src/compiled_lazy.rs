//! Routine bodies that are decoded, and adapted to their `FunctionDef`, on first use
//! (ADR-12026 §2.2).
//!
//! A precompilation hit used to decode every routine of the module and clone each one
//! into its `FunctionDef` at registration, although a program calls a handful. Two
//! handles defer that work:
//!
//! - [`LazyFn`] is one slot of a [`CompiledFns`](crate::opcode::CompiledFns) table. A
//!   slot decoded from the cache holds the raw bytes of its body until something asks
//!   for the `CompiledFunction`.
//! - [`RoutineBody`] is `FunctionDef.compiled`: a [`LazyFn`] plus the signature
//!   facts of the def it is installed as. The first reader gets the adapted body.
//!
//! Both materialize at most once, so the `Arc<CompiledFunction>` a per-call-site inline
//! cache (ADR-0066) keys on is stable from the first read on. The facts registration
//! needs without a body travel beside the bytes (see [`LazyFn::has_nested_exports`]).

use crate::opcode::CompiledFunction;
use std::sync::{Arc, OnceLock};

/// The still-encoded body of a [`LazyFn`] and the symbol table it was encoded with.
struct RawBody {
    bytes: Box<[u8]>,
    symbols: Arc<crate::symbol_serde::SymbolTable>,
}

/// One routine of a [`CompiledFns`](crate::opcode::CompiledFns) table, decoded on first
/// use.
pub struct LazyFn {
    cell: OnceLock<Arc<CompiledFunction>>,
    raw: Option<RawBody>,
    /// Recorded beside the encoded body. `None` for a routine that was never
    /// encoded: its answers are read off the body.
    facts: Option<BodyFacts>,
    /// Compiled ahead of the unit, by a compiler that knew none of the scopes
    /// the routine is written in ([`RoutineBody::settle`]).
    apart: bool,
}

/// What registration asks of a routine body, recorded beside its encoding so
/// that the answer needs no decoding.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub struct BodyFacts {
    /// See [`LazyFn::has_nested_exports`].
    pub nested_exports: bool,
    /// See [`LazyFn::rebinds_outer_variable`].
    pub rebinds: bool,
}

impl BodyFacts {
    // Cost: O(p), p = the body's sub declaration plans.
    pub fn of(body: &CompiledFunction) -> Self {
        Self {
            nested_exports: body.has_nested_export_plans(),
            rebinds: !body.code.free_var_rebinds.is_empty(),
        }
    }
}

impl std::fmt::Debug for LazyFn {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.cell.get() {
            Some(cf) => cf.fmt(f),
            None => f.write_str("LazyFn(<encoded>)"),
        }
    }
}

impl LazyFn {
    /// A slot whose body is already in hand.
    // Cost: O(1).
    pub fn ready(cf: Arc<CompiledFunction>) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(cf);
        Self {
            cell,
            raw: None,
            facts: None,
            apart: false,
        }
    }

    /// A shared slot around a body that is already in hand.
    // Cost: O(1).
    pub fn owned(cf: Arc<CompiledFunction>) -> Arc<Self> {
        Arc::new(Self::ready(cf))
    }

    /// [`Self::owned`] for a body compiled apart from the scopes around it.
    // Cost: O(1).
    pub fn compiled_apart(cf: Arc<CompiledFunction>) -> Arc<Self> {
        Arc::new(Self {
            apart: true,
            ..Self::ready(cf)
        })
    }

    /// A slot that decodes `bytes` (written by `encode_nested`) on first use.
    // Cost: O(1).
    pub fn encoded(
        bytes: Vec<u8>,
        symbols: Arc<crate::symbol_serde::SymbolTable>,
        facts: BodyFacts,
    ) -> Self {
        Self {
            cell: OnceLock::new(),
            raw: Some(RawBody {
                bytes: bytes.into_boxed_slice(),
                symbols,
            }),
            facts: Some(facts),
            apart: false,
        }
    }

    /// The body, decoding it on the first call.
    ///
    /// A cache entry is written by the binary that reads it and is checked against
    /// its checksum when it is loaded (`precomp::bytecode::load_code_entry`), so
    /// damage to the file never reaches this point: a body that still fails to
    /// decode here is an encoder/decoder disagreement, not a bad file.
    // Cost: O(n) on the first call, n = size of the body; O(1) after.
    pub fn get(&self) -> &Arc<CompiledFunction> {
        self.cell.get_or_init(|| {
            let decoded = self.raw.as_ref().and_then(|raw| {
                crate::precomp_codec::decode_body::<CompiledFunction>(&raw.bytes, &raw.symbols).ok()
            });
            match decoded {
                Some(cf) => Arc::new(cf),
                None => {
                    eprintln!(
                        "mutsu: a precompiled routine body does not decode (an encoder/decoder \
                         mismatch, not a damaged file); remove the cache directory and run again"
                    );
                    std::process::exit(70)
                }
            }
        })
    }

    /// Whether the body has been decoded.
    #[doc(hidden)]
    pub fn is_decoded(&self) -> bool {
        self.cell.get().is_some()
    }

    /// Whether the body declares an `is export` routine nested in it
    /// ([`CompiledFunction::has_nested_export_plans`]), answered without decoding the
    /// body when the cache recorded it.
    // Cost: O(1) for a recorded slot; O(p) otherwise, p = sub declaration plans.
    pub fn has_nested_exports(&self) -> bool {
        match self.facts {
            Some(facts) => facts.nested_exports,
            None => self.get().has_nested_export_plans(),
        }
    }

    /// Whether the body rebinds a variable from outside it with `:=`
    /// (`free_var_rebinds`), answered without decoding the body when the cache
    /// recorded it.
    // Cost: O(1) for a recorded slot, or once the body is decoded.
    pub fn rebinds_outer_variable(&self) -> bool {
        match self.facts {
            Some(facts) => facts.rebinds,
            None => !self.get().code.free_var_rebinds.is_empty(),
        }
    }

    /// Mutable access to the body of a slot nobody else shares.
    // Cost: O(n) when the body is decoded here, n = size of the body.
    pub fn body_mut(&mut self) -> Option<&mut Arc<CompiledFunction>> {
        self.get();
        self.facts = None;
        self.raw = None;
        self.cell.get_mut()
    }
}

/// The signature facts of the `FunctionDef` a plan-compiled body is installed as.
///
/// The compiler emits one `CompiledFunction` per declared signature, but
/// registration derives the authoritative signature (normalized `param_defs`, auto
/// `@_`/`%_`, empty-signature and rw/raw flags), so the installed bytecode takes its
/// signature-derived data from the def and re-precomputes everything keyed on it.
/// The parameter vectors are shared with the def and, when unchanged, its plan.
#[derive(Debug, Clone)]
pub struct AdaptInputs {
    pub params: Arc<Vec<String>>,
    pub param_defs: Arc<Vec<crate::ast::ParamDef>>,
    pub return_type: Option<String>,
    pub empty_sig: bool,
    pub is_rw: bool,
    pub is_raw: bool,
    pub is_hidden_from_backtrace: bool,
    pub source_file: Option<String>,
    /// The runtime's named-parameter fast-bind reduction
    /// (`runtime::named_fast_fill`), handed in by the registration that builds
    /// these inputs because it reads the runtime's type checks (ADR-22524 D2).
    pub named_fast_fill: NamedFastFill,
}

/// What the light named-call plan stores for one parameter: `None` when the
/// fast path cannot serve it, else its constant default.
pub type NamedFastFill = fn(&crate::ast::ParamDef) -> Option<Option<crate::value::Value>>;

impl AdaptInputs {
    // Cost: O(1).
    pub fn of(def: &crate::ast::FunctionDef, named_fast_fill: NamedFastFill) -> Self {
        Self {
            named_fast_fill,
            params: def.params.clone(),
            param_defs: def.param_defs.clone(),
            return_type: def.return_type.clone(),
            empty_sig: def.empty_sig,
            is_rw: def.is_rw,
            is_raw: def.is_raw,
            is_hidden_from_backtrace: def.is_hidden_from_backtrace,
            source_file: def.source_file.clone(),
        }
    }

    // Cost: O(n), n = size of the signature plus the nested routine tables.
    fn adapt(&self, compiled: &CompiledFunction) -> Arc<CompiledFunction> {
        let mut adapted = compiled.clone();
        adapted.params = self.params.clone();
        adapted.param_defs = self.param_defs.clone();
        if adapted.return_spec_is_import && adapted.return_type == self.return_type {
            adapted.return_spec_capture_free = false;
        }
        adapted.return_type.clone_from(&self.return_type);
        adapted.empty_sig = self.empty_sig;
        adapted.is_rw = self.is_rw;
        adapted.is_raw = self.is_raw;
        adapted.is_hidden_from_backtrace = self.is_hidden_from_backtrace;
        for trir in [&mut adapted.trir, &mut adapted.multi_trir]
            .into_iter()
            .flatten()
        {
            std::sync::Arc::make_mut(trir).is_hidden_from_backtrace = self.is_hidden_from_backtrace;
        }
        adapted.source_file.clone_from(&self.source_file);
        // The clone carries the memoized `source_file_sym` of the unadapted
        // body (the compile-time ambient file); the def's own file replaces it.
        adapted.source_file_sym_cache = std::sync::OnceLock::new();
        adapted.stamp_source_file(self.source_file.clone());
        // `captured_fatal_mode` (#9521) is already correct on `compiled` -- baked in
        // at compile time (`Compiler::fatal_pragma_active`) -- and the clone above
        // carries it over unchanged. It must NOT be re-captured here from the live
        // interpreter: a HOISTED registration (`hoist_sub_decls`) executes before the
        // declaring statement's own `use fatal;` (if any, earlier in the same scope)
        // has run, and would wrongly bake in `false`.
        adapted.precompute_param_local_slots();
        adapted.precompute_named_call_plan(self.named_fast_fill);
        adapted.precompute_param_name_syms();
        Arc::new(adapted)
    }
}

/// `FunctionDef.compiled`: the bytecode of a registered routine, adapted to the def
/// on first use.
#[derive(Debug)]
pub struct RoutineBody {
    source: Arc<LazyFn>,
    /// `None` installs the compiled body as it is (a proto's `{*}` body).
    adapt: Option<AdaptInputs>,
    adapted: OnceLock<Arc<CompiledFunction>>,
    /// The body the unit compiled where the routine is written, once that is
    /// known, for a routine registered ahead of it ([`Self::settle`]).
    in_place: OnceLock<Box<RoutineBody>>,
}

impl RoutineBody {
    /// A body installed as `source` compiled it.
    // Cost: O(1).
    pub fn plain(source: Arc<LazyFn>) -> Self {
        Self {
            source,
            adapt: None,
            adapted: OnceLock::new(),
            in_place: OnceLock::new(),
        }
    }

    /// A body adapted to `inputs` when first read.
    // Cost: O(1).
    pub fn adapted_to(source: Arc<LazyFn>, inputs: AdaptInputs) -> Self {
        Self {
            source,
            adapt: Some(inputs),
            adapted: OnceLock::new(),
            in_place: OnceLock::new(),
        }
    }

    /// Run `source`, the routine as the unit compiled it in its own scopes,
    /// from now on. A package's routines are registered before the unit is
    /// compiled, by a body that knows none of the scopes around it; every
    /// copy of the def shares this body. The first `source` stays.
    // Cost: O(1) plus the clone of the adapt inputs.
    pub fn settle(&self, source: &Arc<LazyFn>) {
        if self.in_place.get().is_some() || Arc::ptr_eq(&self.source, source) {
            return;
        }
        let _ = self.in_place.set(Box::new(Self {
            source: source.clone(),
            adapt: self.adapt.clone(),
            adapted: OnceLock::new(),
            in_place: OnceLock::new(),
        }));
    }

    /// [`Self::settle`], for a body that was compiled apart from its scopes.
    // Cost: as `settle`.
    pub fn settle_if_apart(&self, source: &Arc<LazyFn>) {
        if self.source.apart {
            self.settle(source);
        }
    }

    /// The compiled routine this body adapts: one per declaration, shared by
    /// every registration of it.
    // Cost: O(1).
    pub fn source(&self) -> &Arc<LazyFn> {
        self.in_place
            .get()
            .map_or(&self.source, |body| &body.source)
    }

    /// The adapted body, producing it on the first call.
    // Cost: O(n) on the first call, n = size of the body's metadata; O(1) after.
    pub fn get(&self) -> &Arc<CompiledFunction> {
        if let Some(body) = self.in_place.get() {
            return body.get();
        }
        match &self.adapt {
            None => self.source.get(),
            Some(inputs) => self.adapted.get_or_init(|| inputs.adapt(self.source.get())),
        }
    }
}

/// Typed access to [`FunctionDef::compiled`](crate::ast::FunctionDef::compiled), the
/// erased slot the AST keeps the routine's [`RoutineBody`] in (ADR-21905 D3).
pub trait RoutineBodySlot {
    /// The body the declaration plan installed, if any.
    fn routine_body(&self) -> Option<&RoutineBody>;

    /// The plan-compiled bytecode of this routine, adapted to the def and decoded
    /// from the precompilation cache on the first call (ADR-12026 §2.2).
    // Cost: O(n) on the first call, n = size of the body's metadata; O(1) after.
    #[inline]
    fn compiled_fn(&self) -> Option<&Arc<CompiledFunction>> {
        self.routine_body().map(RoutineBody::get)
    }
}

impl RoutineBodySlot for crate::ast::FunctionDef {
    // Cost: O(1).
    #[inline]
    fn routine_body(&self) -> Option<&RoutineBody> {
        self.compiled.get::<RoutineBody>()
    }
}
