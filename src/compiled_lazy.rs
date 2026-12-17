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
use crate::symbol::Symbol;
use std::sync::{Arc, OnceLock};

/// The still-encoded body of a [`LazyFn`] and the symbol table it was encoded with.
struct RawBody {
    bytes: Box<[u8]>,
    symbols: Arc<[Symbol]>,
}

/// One routine of a [`CompiledFns`](crate::opcode::CompiledFns) table, decoded on first
/// use.
pub(crate) struct LazyFn {
    cell: OnceLock<Arc<CompiledFunction>>,
    raw: Option<RawBody>,
    /// Recorded beside the encoded body, so registration can skip the body of a
    /// routine that exports nothing nested. `None` for a routine that was never
    /// encoded: its answer is read off the body.
    nested_exports: Option<bool>,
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
    pub(crate) fn ready(cf: Arc<CompiledFunction>) -> Self {
        let cell = OnceLock::new();
        let _ = cell.set(cf);
        Self {
            cell,
            raw: None,
            nested_exports: None,
        }
    }

    /// A shared slot around a body that is already in hand.
    // Cost: O(1).
    pub(crate) fn owned(cf: Arc<CompiledFunction>) -> Arc<Self> {
        Arc::new(Self::ready(cf))
    }

    /// A slot that decodes `bytes` (written by `encode_nested`) on first use.
    // Cost: O(1).
    pub(crate) fn encoded(bytes: Vec<u8>, symbols: Arc<[Symbol]>, nested_exports: bool) -> Self {
        Self {
            cell: OnceLock::new(),
            raw: Some(RawBody {
                bytes: bytes.into_boxed_slice(),
                symbols,
            }),
            nested_exports: Some(nested_exports),
        }
    }

    /// The body, decoding it on the first call.
    ///
    /// A cache entry is written by the binary that reads it and is checked against
    /// its checksum when it is loaded (`precomp::bytecode::load_code_entry`), so
    /// damage to the file never reaches this point: a body that still fails to
    /// decode here is an encoder/decoder disagreement, not a bad file.
    // Cost: O(n) on the first call, n = size of the body; O(1) after.
    pub(crate) fn get(&self) -> &Arc<CompiledFunction> {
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
    #[cfg(test)]
    pub(crate) fn is_decoded(&self) -> bool {
        self.cell.get().is_some()
    }

    /// Whether the body declares an `is export` routine nested in it
    /// ([`CompiledFunction::has_nested_export_plans`]), answered without decoding the
    /// body when the cache recorded it.
    // Cost: O(1) for a recorded slot; O(p) otherwise, p = sub declaration plans.
    pub(crate) fn has_nested_exports(&self) -> bool {
        match self.nested_exports {
            Some(known) => known,
            None => self.get().has_nested_export_plans(),
        }
    }

    /// Mutable access to the body of a slot nobody else shares.
    // Cost: O(n) when the body is decoded here, n = size of the body.
    pub(crate) fn body_mut(&mut self) -> Option<&mut Arc<CompiledFunction>> {
        self.get();
        self.nested_exports = None;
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
#[derive(Debug)]
pub(crate) struct AdaptInputs {
    pub(crate) params: Arc<Vec<String>>,
    pub(crate) param_defs: Arc<Vec<crate::ast::ParamDef>>,
    pub(crate) return_type: Option<String>,
    pub(crate) empty_sig: bool,
    pub(crate) is_rw: bool,
    pub(crate) is_raw: bool,
    pub(crate) is_hidden_from_backtrace: bool,
    pub(crate) source_file: Option<String>,
    /// The runtime's named-parameter fast-bind reduction
    /// (`runtime::named_fast_fill`), handed in by the registration that builds
    /// these inputs because it reads the runtime's type checks (ADR-22524 D2).
    pub(crate) named_fast_fill: NamedFastFill,
}

/// What the light named-call plan stores for one parameter: `None` when the
/// fast path cannot serve it, else its constant default.
pub(crate) type NamedFastFill = fn(&crate::ast::ParamDef) -> Option<Option<crate::value::Value>>;

impl AdaptInputs {
    // Cost: O(1).
    pub(crate) fn of(def: &crate::ast::FunctionDef, named_fast_fill: NamedFastFill) -> Self {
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
        adapted.return_type.clone_from(&self.return_type);
        adapted.empty_sig = self.empty_sig;
        adapted.is_rw = self.is_rw;
        adapted.is_raw = self.is_raw;
        adapted.is_hidden_from_backtrace = self.is_hidden_from_backtrace;
        if let Some(trir) = &mut adapted.trir {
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
pub(crate) struct RoutineBody {
    source: Arc<LazyFn>,
    /// `None` installs the compiled body as it is (a proto's `{*}` body).
    adapt: Option<AdaptInputs>,
    adapted: OnceLock<Arc<CompiledFunction>>,
}

impl RoutineBody {
    /// A body installed as `source` compiled it.
    // Cost: O(1).
    pub(crate) fn plain(source: Arc<LazyFn>) -> Self {
        Self {
            source,
            adapt: None,
            adapted: OnceLock::new(),
        }
    }

    /// A body adapted to `inputs` when first read.
    // Cost: O(1).
    pub(crate) fn adapted_to(source: Arc<LazyFn>, inputs: AdaptInputs) -> Self {
        Self {
            source,
            adapt: Some(inputs),
            adapted: OnceLock::new(),
        }
    }

    /// The compiled routine this body adapts: one per declaration, shared by
    /// every registration of it.
    // Cost: O(1).
    pub(crate) fn source(&self) -> &Arc<LazyFn> {
        &self.source
    }

    /// The adapted body, producing it on the first call.
    // Cost: O(n) on the first call, n = size of the body's metadata; O(1) after.
    pub(crate) fn get(&self) -> &Arc<CompiledFunction> {
        match &self.adapt {
            None => self.source.get(),
            Some(inputs) => self.adapted.get_or_init(|| inputs.adapt(self.source.get())),
        }
    }
}

/// Typed access to [`FunctionDef::compiled`](crate::ast::FunctionDef::compiled), the
/// erased slot the AST keeps the routine's [`RoutineBody`] in (ADR-21905 D3).
pub(crate) trait RoutineBodySlot {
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
