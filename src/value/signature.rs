use super::Value;
use super::ValueView;
use super::sig_elem_flags;
use super::user_facing_type_name;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::symbol::Symbol;
use crate::value::AttrMap;
use crate::value::ValueMap;
use std::collections::HashMap;
use std::sync::{Arc, Mutex, OnceLock};

/// Compiles a synthesized closure body once per key (`runtime::synth_closure`
/// installs it); the value layer cannot name the compiler.
pub(crate) type SynthCompile = fn(
    &str,
    &[String],
    &[ParamDef],
    &[Stmt],
) -> (
    Arc<crate::opcode::CompiledCode>,
    Arc<crate::opcode::CompiledFns>,
);

static SYNTH_COMPILE: OnceLock<SynthCompile> = OnceLock::new();

/// Install the synthesized-closure compiler; the first call wins.
// Cost: O(1).
pub(crate) fn install_synth_compile(compile: SynthCompile) {
    let _ = SYNTH_COMPILE.set(compile);
}

/// A zero-parameter code object running `body`: the shared compiled chunk for
/// that text once the compiler is installed, else an AST body.
// Cost: O(b) for the text key, b = size of the body; the compile happens once
// per distinct text.
fn synthesized_thunk(name: &str, mut body: Vec<Stmt>, is_rw: bool) -> Value {
    // A signature literal (`:(%a = {:a(2)})`) reaches here straight from the
    // parser's expression entry, which has not been through the lowering pass
    // that takes the parse marks off a tree (ADR-12199): the compiler accepts none.
    for stmt in &mut body {
        if let Stmt::Expr(expr) = stmt {
            crate::ast::spelled::strip_parse_marks(expr);
        }
    }
    let Some(compile) = SYNTH_COMPILE.get() else {
        return Value::make_sub(
            Symbol::intern(""),
            Symbol::intern(name),
            Vec::new(),
            Vec::new(),
            body,
            is_rw,
            crate::env::Env::new(),
        );
    };
    let key = {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        format!("{body:?}{is_rw}").hash(&mut hasher);
        format!("signature-thunk:{:x}", hasher.finish())
    };
    let chunk = compile(&key, &[], &[], &body);
    Value::make_sub_compiled(
        Symbol::intern(name),
        Vec::<String>::new(),
        Vec::<ParamDef>::new(),
        body,
        crate::env::Env::new(),
        chunk,
    )
}

pub(crate) use super::signature_smartmatch::{signature_smartmatch, signature_smartmatch_with};

/// What building a `Parameter`/`Signature` value needs from the running
/// program: the declared base type of a `subset`, and the type object a
/// `C[T]` spelling evaluated to. The interpreter implements
/// it (`runtime::decl_types`); a parse-time signature literal passes `None`.
/// A trait rather than `&Interpreter` so `value` does not name the runtime
/// (#10779).
pub(crate) trait SubsetBases {
    /// The base type `name` was declared `of`, or `None` when `name` is not a
    /// registered subset.
    fn subset_base(&self, name: &str) -> Option<String>;

    /// The type object `constraint` (`C[T]` for a `C` with its own
    /// `^parameterize`) already evaluated to, or `None` when it has not been
    /// evaluated or is not such a spelling.
    fn parameterized_type(&self, constraint: &str) -> Option<Value>;

    /// The type object an imported term binds the short spelling `name` to
    /// (`size_t` under `use NativeCall` is NativeCall's own type), or `None`.
    fn type_term(&self, name: &str) -> Option<Value>;

    /// The user-facing name of a runtime type object that is not a Package.
    fn type_object_name(&mut self, value: &Value) -> Option<String>;

    /// Resolve and cache a runtime-constructed parameterized type object.
    fn resolve_parameterized_type(&mut self, constraint: &str) -> Option<Value>;
}

/// The type object a type spelling in a signature denotes: an evaluated
/// `C[T]` (see [`SubsetBases::parameterized_type`]), an imported type term
/// ([`SubsetBases::type_term`]), else the name itself.
// Cost: O(1) expected.
fn signature_type_value(name: &str, interp: Option<&dyn SubsetBases>) -> Value {
    interp
        .and_then(|i| {
            i.parameterized_type(name)
                .map(|ty| match ty.view() {
                    // `^parameterize` built a value, not a type: the nominal
                    // type is its `.WHAT` and the value itself is a
                    // post-constraint (see `parameterization_constraint`).
                    ValueView::Instance { class_name, .. } => Value::Package(class_name),
                    _ => ty,
                })
                .or_else(|| i.type_term(name))
        })
        .unwrap_or_else(|| Value::Package(Symbol::intern(name)))
}

/// The value a `C[T]` type spelling evaluated to when `C`'s `^parameterize`
/// returns an instance rather than a type object (JSONHound's
/// `Either[Short, Long]`). Rakudo makes such a parameter's type the value's
/// `.WHAT` and smartmatches the value as a post-constraint, so it is the
/// first entry of `.constraint_list`.
// Cost: O(1) expected, one cache probe.
fn parameterization_constraint(name: &str, interp: Option<&dyn SubsetBases>) -> Option<Value> {
    if !name.ends_with(']') {
        return None;
    }
    let value = interp?.parameterized_type(name)?;
    matches!(value.view(), ValueView::Instance { .. }).then_some(value)
}

/// Lightweight representation of a signature parameter for runtime use.
///
/// Serializable so a `Signature` literal survives the precompilation cache:
/// the structured data lives in a process-global side table keyed by the
/// instance id ([`SIG_REGISTRY`]), which a cached AST cannot carry, so it
/// travels with the serialized instance instead (see `value::serde_support`).
#[derive(Debug, Clone, Default, serde::Serialize, serde::Deserialize)]
pub(crate) struct SigParam {
    pub(crate) name: String,
    pub(crate) type_constraint: Option<String>,
    /// The `::T` capture name this parameter declares, rendered before the
    /// nominal type in `.gist` (`(::T  $x)`). Held apart from
    /// `type_constraint` for the reason `ParamDef::type_capture` is (#7984): a
    /// parameter can declare a capture and a nominal type at once.
    #[serde(default)]
    pub(crate) type_capture: Option<String>,
    pub(crate) multi_invocant: bool,
    pub(crate) named: bool,
    #[serde(default)]
    pub(crate) named_alias: bool,
    pub(crate) slurpy: bool,
    pub(crate) double_slurpy: bool,
    pub(crate) onearg: bool,
    pub(crate) is_capture: bool,
    pub(crate) is_invocant: bool,
    pub(crate) sigilless: bool,
    pub(crate) required: bool,
    pub(crate) has_default: bool,
    pub(crate) optional_marker: bool,
    pub(crate) sigil: char,
    pub(crate) sub_signature: Option<Vec<SigParam>>,
    pub(crate) outer_sub_signature: Option<Vec<SigParam>>,
    pub(crate) traits: Vec<String>,
    /// The trait-mutated `Parameter` of the declaration this was converted
    /// from (`crate::value::param_trait_meta`). Not serialized.
    #[serde(skip)]
    pub(crate) trait_meta: crate::value::param_trait_meta::ParamTraitMeta,
    pub(crate) code_signature: Option<Box<SigInfo>>,
    pub(crate) where_constraint: Option<Box<Expr>>,
    pub(crate) default_expr: Option<Box<Expr>>,
    pub(crate) literal_value: Option<Value>,
    /// How the parameter's target was written (ADR-15761): a literal
    /// parameter (`sub f(1)`) is [`crate::ast::ParamTarget::Literal`], whatever name it
    /// executes under.
    #[serde(default)]
    pub(crate) target: crate::ast::ParamTarget,
    /// A type spelling that resolved to a constant value in the declaring scope.
    #[serde(skip)]
    pub(crate) resolved_value_constraint: Option<Value>,
    pub(crate) named_names: Vec<String>,
}

/// Complete signature info stored at runtime.
#[derive(Debug, Clone, Default, serde::Serialize, serde::Deserialize)]
pub(crate) struct SigInfo {
    pub(crate) params: Vec<SigParam>,
    pub(crate) return_type: Option<String>,
    /// The declared parameters this signature was built from, when it was
    /// built from a declaration (a routine's `.signature`, a `:(...)`
    /// literal). `params` is the introspection view; these are what the one
    /// signature binder (`Interpreter::bind_function_args_values`) and the
    /// multi-dispatch bindability check run on, so the `nqp::` binder ops
    /// (`p6bindcaptosig`, `p6isbindable`, `p6trialbind`) bind a Signature
    /// value exactly as a call to its routine would. `None` for a signature
    /// assembled from parts (`Signature.new`, a synthesized native one).
    #[serde(default, with = "param_defs_serde")]
    pub(crate) param_defs: Option<std::sync::Arc<Vec<ParamDef>>>,
    /// The routine this signature belongs to, when a parameter carries code
    /// that reads names of the scope the signature is written in (a `where`
    /// clause, a computed default; see [`params_carry_code`]).
    /// `Signature.ACCEPTS(Capture)` binds the capture in that routine's own
    /// scope -- as rakudo's trial bind does -- rather than in the scope of
    /// whoever smartmatches (#18570, #18661). The signature is one object per
    /// declaration, so this is the closure it was last read from (#18728).
    #[serde(skip)]
    pub(crate) binder: Option<Value>,
}

/// Whether a parameter in `params` carries code that reads names of the
/// scope the signature is written in: a `where` clause (`:($x where &ok)`)
/// or a computed default (`:($x = $fallback)`), in a sub-signature too.
// Cost: O(p), p = the parameters, sub-signatures included.
pub(crate) fn params_carry_code(params: &[ParamDef]) -> bool {
    params.iter().any(|p| {
        p.where_constraint.is_some()
            || p.default
                .as_ref()
                .is_some_and(|e| !matches!(e, Expr::Literal(_)))
            || p.sub_signature.as_deref().is_some_and(params_carry_code)
    })
}

/// Serde for [`SigInfo::param_defs`]: the shared `Arc` is written as the plain
/// list (serde's `Arc` support needs its `rc` feature).
mod param_defs_serde {
    use crate::ast::ParamDef;
    use serde::{Deserialize, Deserializer, Serialize, Serializer};
    use std::sync::Arc;

    pub(super) fn serialize<S: Serializer>(
        defs: &Option<Arc<Vec<ParamDef>>>,
        s: S,
    ) -> Result<S::Ok, S::Error> {
        defs.as_deref().serialize(s)
    }

    pub(super) fn deserialize<'de, D: Deserializer<'de>>(
        d: D,
    ) -> Result<Option<Arc<Vec<ParamDef>>>, D::Error> {
        Ok(Option::<Vec<ParamDef>>::deserialize(d)?.map(Arc::new))
    }
}

impl SigParam {
    pub(super) fn is_optional(&self) -> bool {
        self.has_default || self.optional_marker
    }
}

/// ADR-0019 Phase F box F1 mechanism slice: a synthesized generic `Signature`
/// for a native method with no per-method fidelity override -- replaces the
/// prior hardcoded empty `Signature()` every native `Method` object answered.
/// Not a claim of exact Rakudo parity: a raku ground-truth sweep
/// (`todo/deep/adr0019-f1-f2-introspection-canonical-source.md`) found real
/// native signatures range from this raw-capture shape to a generic
/// named-catchall to fully-typed explicit params, with no single pattern
/// derivable from arity alone -- this is "close to correct for most, not
/// exact for all" by design; per-method overrides are a later, separate
/// fidelity slice.
pub(crate) fn synthesize_native_signature(owner: &str) -> SigInfo {
    let invocant = SigParam {
        type_constraint: Some(owner.to_string()),
        is_invocant: true,
        multi_invocant: true,
        sigil: '$',
        required: true,
        ..Default::default()
    };
    let capture = SigParam {
        is_capture: true,
        multi_invocant: true,
        sigil: '$',
        ..Default::default()
    };
    SigInfo {
        params: vec![invocant, capture],
        return_type: None,
        param_defs: None,
        binder: None,
    }
}

// Global registry mapping Signature instance IDs to their SigInfo.
static SIG_REGISTRY: Mutex<Option<HashMap<u64, SigInfo>>> = Mutex::new(None);

// The number of live `InstanceAttrs` of class `Signature` per instance id
// (#13009). A `.clone` copy and a reblessed alias keep the id of the value
// they came from, so an entry of `SIG_REGISTRY` may only go when the last of
// them dies; without this every `Signature` value ever built kept its
// `SigInfo` for the life of the process.
static SIG_REFS: Mutex<Option<HashMap<u64, usize>>> = Mutex::new(None);

/// A `Signature` instance node with `id` was built (a new value, a deep copy
/// or an alias).
// Cost: O(1) expected.
pub(crate) fn sig_instance_born(id: u64) {
    let mut guard = SIG_REFS.lock().unwrap_or_else(|e| e.into_inner());
    *guard
        .get_or_insert_with(HashMap::new)
        .entry(id)
        .or_insert(0) += 1;
}

/// A `Signature` instance node with `id` died; the last one frees the
/// registered `SigInfo`.
// Cost: O(1) expected, plus dropping the SigInfo.
pub(crate) fn sig_instance_died(id: u64) {
    let freed = {
        let mut guard = SIG_REFS.lock().unwrap_or_else(|e| e.into_inner());
        let Some(refs) = guard.as_mut() else { return };
        match refs.get_mut(&id) {
            Some(count) if *count > 1 => {
                *count -= 1;
                false
            }
            Some(_) => {
                refs.remove(&id);
                true
            }
            None => false,
        }
    };
    if freed {
        let info = SIG_REGISTRY
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .as_mut()
            .and_then(|map| map.remove(&id));
        // Dropped outside both locks: a SigInfo holds Values.
        drop(info);
    }
}

fn register_sig_info(id: u64, info: SigInfo) {
    let mut guard = SIG_REGISTRY.lock().unwrap_or_else(|e| e.into_inner());
    let map = guard.get_or_insert_with(HashMap::new);
    map.insert(id, info);
}

/// Point the registered signature `id` at `binder`, the closure whose scope
/// its `ACCEPTS` binds in (#18661). A routine's signature is one object per
/// declaration, as rakudo's is; rakudo's signature reads the scope of the
/// closure cloned last, mutsu's the one whose `.signature` was read last.
// Cost: O(1) under the registry lock.
pub(crate) fn set_sig_binder(id: u64, binder: Value) {
    let old = {
        let mut guard = SIG_REGISTRY.lock().unwrap_or_else(|e| e.into_inner());
        guard
            .as_mut()
            .and_then(|map| map.get_mut(&id))
            .and_then(|info| info.binder.replace(binder))
    };
    // Dropped outside the lock: a Value may run code when it goes.
    drop(old);
}

/// Look up SigInfo by Instance ID.
pub(crate) fn lookup_sig_info(id: u64) -> Option<SigInfo> {
    let guard = SIG_REGISTRY.lock().unwrap();
    guard.as_ref()?.get(&id).cloned()
}

// Global registry mapping user-constructed `Parameter` instance IDs to the
// `SigParam` they were built from (`Parameter.new`, mirroring `SIG_REGISTRY`
// above). A materialized-by-introspection `Parameter` (from `.signature.params`)
// is never registered here, since `sig_param_to_parameter_instance` already had
// its own `SigParam` in hand at the call site; this table exists purely so a
// LATER `Signature.new(:@params, ...)` can recover the `SigParam` each
// already-built `Parameter` in `@params` came from, instead of re-deriving one
// from the Parameter's own rendered display attrs.
static PARAM_REGISTRY: Mutex<Option<HashMap<u64, SigParam>>> = Mutex::new(None);

fn register_param_info(id: u64, param: SigParam) {
    // Poison-tolerant: a panic elsewhere while this lock was held must not
    // turn an unrelated later `Parameter.new` call into a second panic here.
    let mut guard = PARAM_REGISTRY.lock().unwrap_or_else(|e| e.into_inner());
    let map = guard.get_or_insert_with(HashMap::new);
    map.insert(id, param);
}

fn lookup_param_info(id: u64) -> Option<SigParam> {
    let guard = PARAM_REGISTRY.lock().unwrap_or_else(|e| e.into_inner());
    guard.as_ref()?.get(&id).cloned()
}

/// Parse a `$`/`@`/`%`/`&`-sigiled display name (as `Parameter.new(:name(...))`
/// takes it, and as a `Parameter`'s own `.name` attribute renders it) into a
/// sigil and bare name. An unsigiled name is treated as sigilless (`\x`-style),
/// matching how [`build_parameter_attrs`] already renders one back out
/// (`p.name.clone()` verbatim when `p.sigilless`).
fn split_sigiled_name(raw: &str) -> (char, String, bool) {
    let mut chars = raw.chars();
    match chars.next() {
        Some(c @ ('$' | '@' | '%' | '&')) => (c, chars.as_str().to_string(), false),
        _ => ('$', raw.to_string(), true),
    }
}

/// Build a `SigParam` from the named arguments passed to a user-level
/// `Parameter.new(...)` call. `Parameter`/`Signature` are ordinarily built
/// only by the runtime itself (from a real declaration's `ParamDef`s), but
/// Raku exposes both as constructible public types precisely so code can
/// synthesize a signature at runtime (`Template::Classic`'s `template(Signature
/// $sig, Str $source)`, which reconstructs `$sig.perl` into real declaration
/// syntax and `EVAL`s a fresh sub from it — the actual argument binding is
/// always done by the ordinary declaration path once that string exists, not
/// by this constructed value itself). Only the named args ecosystem code has
/// been observed to pass are recognized here; an unrecognized one is ignored
/// rather than rejected, the same tolerance a native constructor would have
/// for a caller that only uses a subset of its full parameter surface.
pub(crate) fn sig_param_from_named_args(
    args: &[Value],
    mut interp: Option<&mut dyn SubsetBases>,
) -> SigParam {
    let mut p = SigParam {
        required: true,
        sigil: '$',
        // Every ordinary declared parameter is `multi_invocant: true`
        // (`param_def_to_sig_param` inherits it from the parser); `false` is
        // reserved for a param *after* an explicit `;;` boundary in a `multi`
        // signature. `SigParam::default()` gives `false`, which would render
        // a synthetic signature as `:(;; $a, $b)` — a spurious leading `;;`
        // that `render_signature` inserts whenever the first param is not
        // multi_invocant.
        multi_invocant: true,
        // An untyped declared param (`sub f($x) {}`) records no type
        // constraint at all, which is why `render_param` omits it — but
        // `Parameter.new` with no `:type` is rakudo's explicit "no
        // constraint given" case, which it renders as the nominal `Any`
        // (verified against `raku`: `Parameter.new(:name('$x')).raku` is
        // `Any $x`, not `$x`).
        type_constraint: Some("Any".to_string()),
        ..Default::default()
    };
    for arg in args {
        let ValueView::Pair(key, value) = arg.view() else {
            continue;
        };
        match key.as_str() {
            "name" => {
                let (sigil, name, sigilless) = split_sigiled_name(&value.to_string_value());
                p.sigil = sigil;
                p.name = name;
                p.sigilless = sigilless;
            }
            "type" => {
                let spelling = match value.view() {
                    ValueView::Package(name) => Some(name.resolve()),
                    ValueView::CustomType(custom) => Some(custom.name.resolve()),
                    ValueView::ParametricRole {
                        base_name,
                        type_args,
                    } => Some(crate::value::parametric_role_name(
                        &base_name.resolve(),
                        type_args,
                    )),
                    ValueView::Mixin(..) => interp.as_deref_mut().and_then(|i| {
                        let name = i.type_object_name(value)?;
                        if name.contains('[') {
                            i.resolve_parameterized_type(&name)?;
                        }
                        Some(name)
                    }),
                    _ => None,
                };
                if let Some(spelling) = spelling {
                    p.type_constraint = Some(spelling);
                }
            }
            "optional" => {
                let optional = value.truthy();
                p.optional_marker = optional;
                p.required = !optional;
            }
            "named" => p.named = value.truthy(),
            "slurpy" => p.slurpy = value.truthy(),
            "multi_invocant" | "multi-invocant" => p.multi_invocant = value.truthy(),
            _ => {}
        }
    }
    p
}

/// [`sig_param_from_named_args`]'s twin: build the `Parameter` Value itself
/// and remember its `SigParam` in [`PARAM_REGISTRY`] under the new instance's
/// id, so a later `Signature.new(:@params, ...)` naming this exact Parameter
/// recovers the same `SigParam` rather than re-deriving an approximation from
/// the Parameter's own rendered attrs.
pub(crate) fn make_parameter_value(param: SigParam, interp: Option<&dyn SubsetBases>) -> Value {
    let val = sig_param_to_parameter_instance(&param, interp);
    if let ValueView::Instance { id, .. } = val.view() {
        register_param_info(id, param);
    }
    val
}

/// Recover the `SigParam` a `Parameter` Value was built from: the exact one
/// if it came from [`make_parameter_value`], or a minimal one derived from its
/// own `.name` attribute otherwise (a `Parameter` pulled from `.signature.params`
/// introspection rather than freshly constructed — name is enough to `.perl`
/// it back into valid, if less richly typed, declaration syntax).
fn sig_param_from_parameter_value(v: &Value) -> SigParam {
    if let ValueView::Instance { id, .. } = v.view()
        && let Some(p) = lookup_param_info(id)
    {
        return p;
    }
    let mut p = SigParam {
        required: true,
        sigil: '$',
        multi_invocant: true,
        ..Default::default()
    };
    if let ValueView::Instance { attributes, .. } = v.view() {
        let map = attributes.as_map();
        if let Some(name_val) = map.get("name") {
            let (sigil, name, sigilless) = split_sigiled_name(&name_val.to_string_value());
            p.sigil = sigil;
            p.name = name;
            p.sigilless = sigilless;
        }
        // Round-tripping an introspected `Parameter` through `Signature.new`
        // renders its type explicitly even when the original declaration was
        // untyped (verified against `raku`: `Signature.new(:params(&f.signature.params)).raku`
        // shows `Any $x`, even though `&f.signature.raku` itself — never
        // passing back through `Signature.new` — shows plain `$x`).
        if let Some(spelling) = parameter_type_spelling(&map) {
            p.type_constraint = Some(spelling);
        }
    }
    p
}

/// Build a `SigInfo` from the named arguments passed to a user-level
/// `Signature.new(:@params, :$returns)` call — [`sig_param_from_named_args`]'s
/// counterpart one level up. `:params` is expected to be the array of
/// `Parameter` instances Raku's own `Signature.new` takes; `:returns` a type
/// object (`Mu`, the untyped default, is dropped rather than rendered, so
/// `.perl` on a signature with no declared return type omits the arrow exactly
/// as one declared without `-->` would).
pub(crate) fn sig_info_from_new_args(args: &[Value]) -> SigInfo {
    let mut params: Vec<SigParam> = Vec::new();
    // An ordinary declared signature with no `-->` records no return type at
    // all (`render_signature` then omits the arrow entirely) -- but
    // `Signature.new` with no `:returns` is rakudo's explicit "no return type
    // given" case, which it renders as the nominal `Mu` (verified against
    // `raku`: `Signature.new(:params(())).raku` is `:( --> Mu)`, not `:()`).
    let mut return_type: Option<String> = Some("Mu".to_string());
    for arg in args {
        let ValueView::Pair(key, value) = arg.view() else {
            continue;
        };
        match key.as_str() {
            "params" => {
                params = crate::value::to_list::value_to_list(value)
                    .iter()
                    .map(sig_param_from_parameter_value)
                    .collect();
            }
            "returns" => {
                if let ValueView::Package(name) = value.view() {
                    return_type = Some(name.resolve());
                }
            }
            _ => {}
        }
    }
    SigInfo {
        params,
        return_type,
        param_defs: None,
        binder: None,
    }
}

/// Stable identity key for [`cached_sub_signature`]/[`cache_sub_signature`].
/// Wraps whichever `Arc` a rebuilt `SubData` clones from the registry's own
/// `FunctionDef` — see `Interpreter::sub_signature_cache_key`, which builds
/// one of these — or a plain id when neither is available.
///
/// Holding the `Arc` itself (not just its pointer address as a `usize`/
/// `String`) is required for CORRECTNESS, not just convenience: as long as a
/// key lives inside the cache map, the `Arc` it holds cannot be dropped, so
/// the allocation it points to can never be freed and its address reused by
/// an unrelated LATER declaration. A bare pointer-address key does not have
/// this property and aliased two different declarations together under
/// `MUTSU_GC=on` (the gc-stress CI job): an earlier declaration's
/// `CompiledFunction` was freed once nothing else referenced it, and a later,
/// unrelated declaration's `CompiledFunction` was allocated at the exact same
/// address, so both hashed to the same cache entry — `roast/S06-signature/
/// arity.t` caught this (`&a.arity` read back `.assuming(1)`'s reduced arity
/// after the primed clone's OWN key, sharing `compiled_routine`, had already
/// evicted-by-alias the original's cached signature).
// `CompiledFunction`/`CompiledCode` contain interior mutability (e.g. a
// `OnceLock`), which clippy's `mutable_key_type` lint flags on any HashMap
// key that reaches them. Sound here regardless: `Eq`/`Hash` below key
// exclusively on the `Arc`'s pointer address, never on any interior-mutable
// field, so mutating what a key's `Arc` points to cannot desync the map.
#[allow(clippy::mutable_key_type)]
pub(crate) enum SubSignatureKey {
    Routine(std::sync::Arc<crate::opcode::CompiledFunction>),
    Code(std::sync::Arc<crate::opcode::CompiledCode>),
    Id(u64),
    /// A method looked up via `.^lookup`/`.^find_method`
    /// (`classhow_lookup_impl`), keyed on `"{owner}::{name}#{candidate_idx}"`.
    /// Unlike the sub case, there is no `Arc<CompiledFunction>`/
    /// `Arc<CompiledCode>` to reuse here: `classhow_lookup_impl` builds the
    /// `Method` Instance (and its `Signature`) straight from the AST
    /// `MethodDef` stored in the registry on every call, with neither field
    /// set — so without this variant, every `.^find_method(...).signature`
    /// read fell back to `Id`, which is fresh per call and never hits (see
    /// `todo/tickets/method-lookup-signature-has-no-stable-identity.md`, now
    /// `news/2026-08/`). The candidate index disambiguates same-named `multi`
    /// candidates, matching the sub-side comment above on why a name-only key
    /// is wrong.
    Method(String),
    /// A name-based `Routine` handle with no materialized candidate (such as
    /// `&say`). The package disambiguates same-named builtins and methods.
    RoutineHandle(String),
    /// A regex value. Each variant owns the payload `Arc`, keeping its
    /// allocation live for as long as the cache key can name it.
    Regex(RegexSignatureKey),
}

/// The owned payload identity of a NaN-boxed regex value.
// `RegexClosure` and `RegexAdverbs` contain interior-mutability-reachable
// values, but equality and hashing below use only their allocation addresses.
pub(crate) enum RegexSignatureKey {
    Plain(std::sync::Arc<String>),
    Adverbs(std::sync::Arc<crate::value::RegexAdverbs>),
    Closure(std::sync::Arc<crate::value::RegexClosure>),
}

impl PartialEq for RegexSignatureKey {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Plain(a), Self::Plain(b)) => std::sync::Arc::ptr_eq(a, b),
            (Self::Adverbs(a), Self::Adverbs(b)) => std::sync::Arc::ptr_eq(a, b),
            (Self::Closure(a), Self::Closure(b)) => std::sync::Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl Eq for RegexSignatureKey {}

impl std::hash::Hash for RegexSignatureKey {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            Self::Plain(a) => (std::sync::Arc::as_ptr(a) as usize).hash(state),
            Self::Adverbs(a) => (std::sync::Arc::as_ptr(a) as usize).hash(state),
            Self::Closure(a) => (std::sync::Arc::as_ptr(a) as usize).hash(state),
        }
    }
}

impl PartialEq for SubSignatureKey {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Routine(a), Self::Routine(b)) => std::sync::Arc::ptr_eq(a, b),
            (Self::Code(a), Self::Code(b)) => std::sync::Arc::ptr_eq(a, b),
            (Self::Id(a), Self::Id(b)) => a == b,
            (Self::Method(a), Self::Method(b)) => a == b,
            (Self::RoutineHandle(a), Self::RoutineHandle(b)) => a == b,
            (Self::Regex(a), Self::Regex(b)) => a == b,
            _ => false,
        }
    }
}

impl Eq for SubSignatureKey {}

impl std::hash::Hash for SubSignatureKey {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            Self::Routine(a) => (std::sync::Arc::as_ptr(a) as usize).hash(state),
            Self::Code(a) => (std::sync::Arc::as_ptr(a) as usize).hash(state),
            Self::Id(id) => id.hash(state),
            Self::Method(key) => key.hash(state),
            Self::RoutineHandle(key) => key.hash(state),
            Self::Regex(key) => key.hash(state),
        }
    }
}

impl SubSignatureKey {
    pub(crate) fn from_routine(arc: std::sync::Arc<crate::opcode::CompiledFunction>) -> Self {
        Self::Routine(arc)
    }
    pub(crate) fn from_code(arc: std::sync::Arc<crate::opcode::CompiledCode>) -> Self {
        Self::Code(arc)
    }
    pub(crate) fn from_id(id: u64) -> Self {
        Self::Id(id)
    }
    pub(crate) fn from_method(owner: &str, name: &str, candidate_idx: usize) -> Self {
        let qualified = crate::qualified::qualified(
            crate::symbol::Symbol::intern(owner),
            crate::symbol::Symbol::intern(name),
        );
        Self::Method(format!("{}#{candidate_idx}", qualified.as_str()))
    }
    pub(crate) fn from_routine_handle(package: &str, name: &str) -> Self {
        Self::RoutineHandle(
            crate::qualified::qualified(
                crate::symbol::Symbol::intern(package),
                crate::symbol::Symbol::intern(name),
            )
            .as_str()
            .to_string(),
        )
    }
    pub(crate) fn from_regex(key: RegexSignatureKey) -> Self {
        Self::Regex(key)
    }
}

/// Cache of the fully materialized `Signature` Value already built for a
/// given callable. Without this, every `.signature` read rebuilt a brand new
/// `Signature` instance (and therefore a brand new `Parameter` array) from
/// scratch, so `&f.signature.params[0]` had no stable identity:
/// `&f.signature.params[0] === &f.signature.params[0]` was False, and a mixin
/// applied to one materialization vanished on the next read
/// (`todo/tickets/parameter-objects-have-no-stable-identity.md`). Caching the
/// whole `Signature` Value (not just its `params` array) matches raku, where
/// `&f.signature === &f.signature` also holds.
static SUB_SIGNATURE_CACHE: Mutex<Option<HashMap<SubSignatureKey, Value>>> = Mutex::new(None);

/// Look up the cached `Signature` Value for a callable identified by `key`.
pub(crate) fn cached_sub_signature(key: &SubSignatureKey) -> Option<Value> {
    let guard = SUB_SIGNATURE_CACHE.lock().unwrap();
    guard.as_ref()?.get(key).cloned()
}

/// Cache `signature` as the `Signature` Value for the callable identified by
/// `key`, so later reads return the same instance.
// See `SubSignatureKey`'s own doc comment for why `mutable_key_type` is a
// false positive here.
#[allow(clippy::mutable_key_type)]
pub(crate) fn cache_sub_signature(key: SubSignatureKey, signature: Value) {
    let mut guard = SUB_SIGNATURE_CACHE.lock().unwrap();
    let map = guard.get_or_insert_with(HashMap::new);
    map.insert(key, signature);
}

/// Whether a parameter name is one of the synthetic placeholders the parser
/// gives an *anonymous* parameter (`$`, `$?`, `@?`, `%?`, a bare `::T` capture,
/// a subsignature carrier). The parameter has no user-visible name, so both
/// `.gist` of a Signature and a binding error message have to render it the way
/// rakudo does -- as a bare sigil, or as `<anon>` -- never as the placeholder.
pub fn is_anonymous_param_name(name: &str) -> bool {
    name == "_capture"
        || name == crate::ast::TYPE_ONLY_PARAM
        // A bare `::T` / `::T:` capture carries a synthetic parameter name; the
        // parameter itself is anonymous, and rakudo renders it as a bare `$`.
        || name.starts_with(crate::ast::TYPE_CAPTURE_PREFIX)
        || name.starts_with("__ANON_STATE#")
        || name == "__ANON_OPTIONAL__"
        || name == crate::ast::PARENS_PARAM
        || name == "__ANON_ARRAY__"
        || name == "__ANON_HASH__"
        || name == "@__ANON_ARRAY__"
        || name == "%__ANON_HASH__"
}

/// Convert a ParamDef (from the parser) to a SigParam (for runtime).
pub(crate) fn param_def_to_sig_param(p: &ParamDef) -> SigParam {
    let is_capture = p.slurpy && (p.name == "_capture" || p.sigilless);
    let is_implicit_topic = p.block_param && p.name == "$_";

    let sigil = if p.name.starts_with('@') {
        '@'
    } else if p.name.starts_with('%') {
        '%'
    } else if p.name.starts_with('&') {
        '&'
    } else {
        '$'
    };

    let name = if is_implicit_topic {
        "_".to_string()
    } else if is_anonymous_param_name(&p.name) || p.is_implicit_invocant() {
        // A parser-synthesized invocant (`Foo:D:`) is stored as `self` for the
        // binder, but the source never named it: it introspects as `$`.
        String::new()
    } else if p.name.starts_with('@') || p.name.starts_with('%') || p.name.starts_with('&') {
        p.name[1..].to_string()
    } else {
        p.name.clone()
    };
    let name = if p.named {
        name.strip_prefix(':').unwrap_or(&name).to_string()
    } else {
        name
    };

    let is_anon_optional = p.name == "__ANON_OPTIONAL__";
    let optional_marker =
        is_anon_optional || p.optional_marker || (!p.required && !p.slurpy && p.named);

    // For named params with alias sub-signatures like :x($a) or :x(:y(:z($a))),
    // extract named_names for introspection.
    let named_names = collect_named_names(p, &name, is_capture);

    // Infer type from literal value if no explicit type constraint
    let type_constraint = p.type_constraint.clone().or_else(|| {
        p.literal_value.as_ref().map(|lit| match lit.view() {
            ValueView::Int(_) | ValueView::BigInt(_) => "Int".to_string(),
            ValueView::Num(_) => "Num".to_string(),
            ValueView::Str(_) => "Str".to_string(),
            ValueView::Rat(_, _) => "Rat".to_string(),
            ValueView::Bool(_) => "Bool".to_string(),
            _ => "Any".to_string(),
        })
    });

    SigParam {
        name,
        target: p.target,
        type_constraint,
        type_capture: p.type_capture.clone(),
        // The synthetic topic parameter is rendered after the top-level `;;`
        // separator, even though it is not an explicit invocant in the AST.
        multi_invocant: p.multi_invocant && !is_implicit_topic,
        named: p.named,
        named_alias: p.named_alias,
        slurpy: p.slurpy && !is_capture,
        double_slurpy: p.double_slurpy,
        onearg: p.onearg,
        is_capture,
        is_invocant: p.is_invocant,
        sigilless: p.sigilless,
        required: p.required,
        has_default: p.default.is_some(),
        optional_marker,
        sigil,
        sub_signature: p
            .sub_signature
            .as_ref()
            .map(|subs| subs.iter().map(param_def_to_sig_param).collect()),
        outer_sub_signature: p
            .outer_sub_signature
            .as_ref()
            .map(|subs| subs.iter().map(param_def_to_sig_param).collect()),
        traits: if is_implicit_topic {
            let mut traits = p.traits.clone();
            if !traits.iter().any(|trait_name| trait_name == "raw") {
                traits.push("raw".to_string());
            }
            traits
        } else {
            p.traits.clone()
        },
        trait_meta: p.trait_meta.clone(),
        code_signature: p
            .code_signature
            .as_ref()
            .map(|(params, ret)| Box::new(param_defs_to_sig_info(params, ret.clone()))),
        where_constraint: p.where_constraint.clone(),
        default_expr: p.default.as_ref().map(|e| Box::new(e.clone())),
        literal_value: p.literal_value.clone(),
        resolved_value_constraint: None,
        named_names,
    }
}

/// Collect the externally usable names of a named parameter: the primary name
/// for a plain `:$x`, plus the alias chain for alias sub-signatures (`:x($a)`,
/// `:x(:y(:z($a)))`). Slurpy `*%h` and captures have no named_names.
pub(crate) fn collect_named_names(p: &ParamDef, name: &str, is_capture: bool) -> Vec<String> {
    if !p.named || is_capture || name.is_empty() {
        return Vec::new();
    }
    // A twigil names the variable, not the argument: `:$*bli` / `:$!x` are
    // passed as `bli` / `x`.
    let mut names = vec![name.trim_start_matches(['*', '!', '.']).to_string()];
    if let Some(subs) = &p.sub_signature
        && subs.len() == 1
    {
        collect_named_names_recursive(&subs[0], &mut names);
    }
    // Rakudo reports alias chains innermost-first (`:z(:w(:v($b)))` gives
    // `("v", "w", "z")`).
    names.reverse();
    names
}

/// Recursively collect named alias names from nested `:x(:y(:z($a)))` patterns.
fn collect_named_names_recursive(pd: &ParamDef, names: &mut Vec<String>) {
    let inner_name =
        if pd.name.starts_with('@') || pd.name.starts_with('%') || pd.name.starts_with('&') {
            pd.name[1..].to_string()
        } else {
            pd.name.clone()
        };

    // Every named link of the chain is a name the argument can be passed by,
    // the innermost one (`:@regex` in `:r(:@regex)`) included; a positional
    // inner param (`$a` in `:x($a)`) is only the variable.
    if pd.named {
        names.push(inner_name.trim_start_matches(['*', '!', '.']).to_string());
        if let Some(ref subs) = pd.sub_signature
            && subs.len() == 1
        {
            collect_named_names_recursive(&subs[0], names);
        }
    }
}

/// The parameter that actually declares the variable: for a named alias chain
/// (`:r(:@regex)`, `:x($a)`) the innermost link, otherwise `p` itself. Its
/// sigil and name are what `.sigil` / `.usage-name` report.
fn variable_param(p: &SigParam) -> &SigParam {
    let mut current = p;
    while current.named
        && let Some(subs) = &current.sub_signature
        && let [inner] = subs.as_slice()
    {
        current = inner;
    }
    current
}

/// Convert `Vec<ParamDef>` and optional return type to `SigInfo`.
pub(crate) fn param_defs_to_sig_info(params: &[ParamDef], return_type: Option<String>) -> SigInfo {
    SigInfo {
        params: params.iter().map(param_def_to_sig_param).collect(),
        return_type,
        param_defs: Some(std::sync::Arc::new(params.to_vec())),
        binder: None,
    }
}

/// Create a Signature Value from SigInfo. `interp` is used to nominalize
/// user-declared subset parameter types (see `resolve_subset_base`); pass
/// `None` when no interpreter is available (e.g. parse-time signature
/// literals), which leaves subset types unresolved as before.
pub(crate) fn make_signature_value(info: SigInfo, interp: Option<&dyn SubsetBases>) -> Value {
    make_signature_value_with_owner(info, None, interp)
}

thread_local! {
    /// The synthesized signature of a native method, one per owner: Rakudo
    /// answers the same `Method` (hence one `Signature`) for every lookup, and
    /// each fresh value would stay in `SIG_REGISTRY` for the life of the process.
    static NATIVE_SIGNATURES: std::cell::RefCell<std::collections::HashMap<String, Value>> =
        std::cell::RefCell::new(std::collections::HashMap::new());
}

/// The `Signature` of a native method owned by `owner`, built once per owner
/// and thread.
// Cost: O(1) after the first call per owner; O(p) to build, p = parameters.
pub(crate) fn native_signature_value(owner: &str, interp: &dyn SubsetBases) -> Value {
    if let Some(cached) = NATIVE_SIGNATURES.with(|c| c.borrow().get(owner).cloned()) {
        return cached;
    }
    let value = make_signature_value(synthesize_native_signature(owner), Some(interp));
    NATIVE_SIGNATURES.with(|c| c.borrow_mut().insert(owner.to_string(), value.clone()));
    value
}

/// Create a Signature Value from SigInfo, with an optional owner sub key
/// for parameter doc comment lookup.
pub(crate) fn make_signature_value_with_owner(
    info: SigInfo,
    owner_key: Option<String>,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    let raku_str = render_signature(&info);
    // .gist is like .raku but without the leading ':'
    let gist_str = raku_str.strip_prefix(':').unwrap_or(&raku_str).to_string();
    let mut attrs = HashMap::new();
    attrs.insert("raku".to_string(), Value::str(raku_str.clone()));
    attrs.insert("perl".to_string(), Value::str(raku_str.clone()));
    attrs.insert("gist".to_string(), Value::str(gist_str));
    attrs.insert(
        "params".to_string(),
        make_params_value_with_owner(&info.params, &owner_key, interp),
    );
    // `.returns` yields the return-type type object, defaulting to `Mu` when
    // the signature declares no explicit return type. (Signature has no `.of`.)
    let return_type = info.return_type.clone().unwrap_or_else(|| "Mu".to_string());
    attrs.insert(
        "returns".to_string(),
        signature_type_value(&return_type, interp),
    );
    let val = Value::make_instance(Symbol::intern("Signature"), attrs);
    // Register the SigInfo for later lookup (smartmatch, etc.)
    if let ValueView::Instance { id, .. } = val.view() {
        register_sig_info(id, info);
    }
    val
}

fn make_params_value_from_sig_params(
    params: &[SigParam],
    interp: Option<&dyn SubsetBases>,
) -> Value {
    let values: Vec<Value> = params
        .iter()
        .map(|p| sig_param_to_parameter_instance(p, interp))
        .collect();
    Value::array(values)
}

fn make_params_value_with_owner(
    params: &[SigParam],
    owner_key: &Option<String>,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    let values: Vec<Value> = params
        .iter()
        .map(|p| sig_param_to_parameter_instance_with_owner(p, owner_key, interp))
        .collect();
    Value::array(values)
}

fn sig_param_to_parameter_instance_with_owner(
    p: &SigParam,
    owner_key: &Option<String>,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    if let Some(object) = p.trait_meta.get() {
        return object;
    }
    // Build the base parameter attrs
    let mut attrs = build_parameter_attrs(p, interp);
    // Inject owner sub key for doc comment lookup
    if let Some(key) = owner_key {
        attrs.insert("__mutsu_owner_sub".to_string(), Value::str(key.clone()));
    }
    Value::make_instance(Symbol::intern("Parameter"), attrs)
}

/// The `Parameter` for `p`: the object its custom traits mutated when one
/// ran (`crate::value::param_trait_meta`), else a fresh one.
fn sig_param_to_parameter_instance(p: &SigParam, interp: Option<&dyn SubsetBases>) -> Value {
    if let Some(object) = p.trait_meta.get() {
        return object;
    }
    let attrs = build_parameter_attrs(p, interp);
    Value::make_instance(Symbol::intern("Parameter"), attrs)
}

/// A fresh `Parameter` for the declaration `p`, never the one a trait
/// mutated: the object a custom trait candidate is handed.
pub(crate) fn fresh_parameter_value_from_param_def(
    p: &ParamDef,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    let attrs = build_parameter_attrs(&param_def_to_sig_param(p), interp);
    Value::make_instance(Symbol::intern("Parameter"), attrs)
}

/// Build a standalone `Parameter` Value that knows which routine declared it,
/// the same way one materialized from `.signature.params` does. Used to give a
/// `#=`-documented parameter a concrete `WHEREFORE` in `$=pod` (see
/// `Interpreter::collect_pod_declarants`), where no `Signature` has been
/// materialized yet.
pub(crate) fn make_parameter_value_for_owner(
    param: &SigParam,
    owner_key: &str,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    sig_param_to_parameter_instance_with_owner(param, &Some(owner_key.to_string()), interp)
}

/// The base nominal type of a builtin subset, or `None` for any other type
/// name. `UInt` (`subset UInt of Int where * >= 0`) is the only builtin subset
/// with a distinct base.
// Cost: O(1).
pub(crate) fn builtin_subset_base(name: &str) -> Option<&'static str> {
    match name {
        "UInt" => Some("Int"),
        _ => None,
    }
}

/// The base nominal type of a user-declared subset, resolved via the
/// runtime's subset registry (walking a subset-of-subset chain to the first
/// non-subset base), or `None` when `interp` is unavailable (parse-time
/// signature literals) or `name` is not a registered subset. Unlike
/// `Interpreter::nominalize_type_name`, this does not also strip `:D`/`:U`/
/// `:_` or unwrap coercion types — those are unrelated to subset resolution
/// and changing that behavior here is out of scope.
fn resolve_subset_base(name: &str, interp: Option<&dyn SubsetBases>) -> Option<String> {
    let interp = interp?;
    let mut current = name.to_string();
    let mut resolved = false;
    loop {
        let next_base = interp.subset_base(&current);
        match next_base {
            Some(base) if !base.is_empty() && base != current => {
                current = base;
                resolved = true;
            }
            _ => break,
        }
    }
    resolved.then_some(current)
}

fn build_parameter_attrs(p: &SigParam, interp: Option<&dyn SubsetBases>) -> ValueMap {
    let mut attrs = ValueMap::default();
    // The sigil of the variable itself: `:r(:@regex)` is an `@` parameter.
    let sigil = variable_param(p).sigil;
    // .name returns the sigiled name (e.g., "$x", "@pos", "%named")
    // For named params with aliases (:x($a)), resolve the inner variable name
    let display_name = if !p.named_names.is_empty() {
        // Has named aliases — get innermost variable name from sub_signature
        resolve_inner_display_name(p)
    } else if p.name.is_empty() || p.is_capture || p.sigilless {
        p.name.clone()
    } else {
        // A positional placeholder (`$^x`) is stored with its twigil, but the
        // parameter's own name is the plain `$x`, as in rakudo.
        format!("{}{}", p.sigil, p.name.strip_prefix('^').unwrap_or(&p.name))
    };
    attrs.insert("name".to_string(), Value::str(display_name));

    // type: resolve to type object (Package) instead of string
    // type_captures: extract ::T style type capture names
    let mut type_captures: Vec<Value> = Vec::new();
    if let Some(name) = &p.type_capture {
        type_captures.push(Value::str(name.clone()));
    }
    let type_val = match &p.type_constraint {
        // `::?CLASS` / `::?ROLE` / `::(expr)` still reach here with their `::`
        // prefix (see `ParamDef::captured_type_name`); an ident capture is
        // carried by `type_capture` above and leaves `type_constraint` free for
        // the nominal half.
        Some(t) if let Some(captured) = crate::qualified::type_capture_name(t) => {
            type_captures.push(Value::str(captured.to_string()));
            Value::Package(crate::symbol::wk::any())
        }
        // A parameter that is ONLY a capture (`::T $x`) has no nominal type:
        // rakudo reports `.type` as `Any`, not the sigil's container role.
        None if !type_captures.is_empty() && sigil == '$' => {
            Value::Package(crate::symbol::wk::any())
        }
        // `Int @x` / `Int %h` constrain the *element* type; the parameter's
        // own type is the parameterized container role.
        Some(t) if sigil == '@' => Value::Package(Symbol::intern(&format!("Positional[{t}]"))),
        Some(t) if sigil == '%' => Value::Package(Symbol::intern(&format!("Associative[{t}]"))),
        // A subset type is nominalized: `.type` reports the base nominal type
        // and the subset itself becomes a `.constraints` entry (rakudo:
        // `sub f(UInt :$p) {}` has `.type` Int and `.constraints` all(UInt)).
        // Builtin subsets resolve unconditionally; user-declared subsets
        // resolve when `interp` is available (not the case for parse-time
        // signature literals, which leave the subset name unresolved).
        Some(_)
            if let Some(ValueView::Instance { class_name, .. }) =
                p.resolved_value_constraint.as_ref().map(Value::view) =>
        {
            Value::Package(class_name)
        }
        Some(t) => {
            // `.type` is the nominal type; a definedness smiley is reported
            // by `.modifier` instead (rakudo: `sub f(Mem:D $x)` has `.type`
            // Mem, `.modifier` ":D").
            let t = t
                .strip_suffix(definedness_modifier(Some(t)))
                .filter(|base| !base.is_empty())
                .unwrap_or(t);
            let base = builtin_subset_base(t)
                .map(str::to_string)
                .or_else(|| resolve_subset_base(t, interp));
            signature_type_value(base.as_deref().unwrap_or(t), interp)
        }
        // Untyped params: the sigil implies the container role.
        None => Value::Package(Symbol::intern(match sigil {
            '@' => "Positional",
            '%' => "Associative",
            '&' => "Callable",
            _ => "Any",
        })),
    };
    // `.nominal_type` drops a coercion's source type (`Int(Str)` is `Int`),
    // `.coerce_type` is that target type (`Mu` when the type is no coercion),
    // and `.of` is the type itself.
    let (nominal_type, coerce_type) = match type_val.view() {
        ValueView::Package(name) => match name.resolve().split_once('(') {
            Some((target, _)) if !target.is_empty() => (
                Value::Package(Symbol::intern(target)),
                Value::Package(Symbol::intern(target)),
            ),
            _ => (type_val.clone(), Value::Package(Symbol::intern("Mu"))),
        },
        _ => (type_val.clone(), Value::Package(Symbol::intern("Mu"))),
    };
    attrs.insert("nominal_type".to_string(), nominal_type);
    attrs.insert("coerce_type".to_string(), coerce_type);
    attrs.insert("of".to_string(), type_val.clone());
    attrs.insert(
        "untyped".to_string(),
        Value::Bool(p.type_constraint.as_deref() == Some("Mu")),
    );
    attrs.insert("onearg".to_string(), Value::Bool(p.onearg));
    // TODO: `is item` is not a parameter trait here yet (the declaration is
    // refused), so no parameter is itemized.
    attrs.insert("is-item".to_string(), Value::FALSE);
    attrs.insert("type".to_string(), type_val);
    attrs.insert("type_captures".to_string(), Value::array(type_captures));

    // Any slurpy variant (*@a, **@a, +a) reports true here — `slurpy` and
    // `onearg`/`double_slurpy` are tracked as separate flags internally,
    // but Raku's `Parameter.slurpy` is true for all three.
    let is_slurpy_any = p.slurpy || p.double_slurpy || p.onearg;
    // Slurpy hash (*%named) is considered named in Raku
    let is_named = p.named || (p.slurpy && sigil == '%');
    attrs.insert("named".to_string(), Value::Bool(is_named));
    attrs.insert("slurpy".to_string(), Value::Bool(is_slurpy_any));
    attrs.insert("sigil".to_string(), Value::str(sigil.to_string()));
    attrs.insert("multi-invocant".to_string(), Value::Bool(p.multi_invocant));

    // readonly: true unless rw/raw/copy/sigilless
    let is_rw = p.traits.iter().any(|t| t == "rw");
    let is_raw = p.traits.iter().any(|t| t == "raw") || p.sigilless;
    let is_copy = p.traits.iter().any(|t| t == "copy");
    let readonly = !is_rw && !is_raw && !is_copy;
    attrs.insert("readonly".to_string(), Value::Bool(readonly));
    attrs.insert("rw".to_string(), Value::Bool(is_rw));
    attrs.insert("raw".to_string(), Value::Bool(is_raw));
    attrs.insert("copy".to_string(), Value::Bool(is_copy));

    // optional
    attrs.insert("optional".to_string(), Value::Bool(p.is_optional()));

    // `$!flags`: the same properties as rakudo's one-word bit field, so the
    // MOP can read and write them (`Parameter.^attributes`).
    let flags = sig_elem_flags::flags_word(&sig_elem_flags::FlagInputs {
        sigil,
        twigil: extract_twigil(&variable_param(p).name),
        invocant: p.is_invocant,
        multi_invocant: p.multi_invocant,
        rw: is_rw,
        copy: is_copy,
        raw: is_raw || p.is_capture,
        optional: p.is_optional() && !is_slurpy_any && !p.is_capture,
        capture: p.is_capture,
        slurpy_pos: p.slurpy && !p.double_slurpy && !p.onearg && sigil != '%',
        slurpy_named: p.slurpy && sigil == '%',
        slurpy_lol: p.double_slurpy,
        slurpy_onearg: p.onearg,
        definedness: definedness_modifier(p.type_constraint.as_deref()),
        coercive: p
            .type_constraint
            .as_deref()
            .is_some_and(|t| t.ends_with(')') && t.contains('(')),
        default_is_literal: matches!(p.default_expr.as_deref(), Some(Expr::Literal(_))),
    });
    attrs.insert("flags".to_string(), Value::int(flags));
    // Read by `parameter_to_raku`: a literal parameter's constraint is the
    // literal itself, not a `where` clause.
    attrs.insert(
        "literal".to_string(),
        Value::Bool(p.target == crate::ast::ParamTarget::Literal),
    );

    // invocant
    attrs.insert("invocant".to_string(), Value::Bool(p.is_invocant));

    // positional: not named, not capture, and not any slurpy variant
    attrs.insert(
        "positional".to_string(),
        Value::Bool(!p.named && !p.is_capture && !is_slurpy_any),
    );

    // capture
    attrs.insert("capture".to_string(), Value::Bool(p.is_capture));
    attrs.insert("sigilless".to_string(), Value::Bool(p.sigilless));

    // named_names
    let named_names_val: Vec<Value> = p
        .named_names
        .iter()
        .map(|n| Value::str(n.clone()))
        .collect();
    attrs.insert("named_names".to_string(), Value::array(named_names_val));

    // prefix: ** for double_slurpy, + for onearg, * for slurpy, else ""
    let prefix = if p.double_slurpy {
        "**"
    } else if p.onearg {
        "+"
    } else if p.slurpy {
        "*"
    } else {
        ""
    };
    attrs.insert("prefix".to_string(), Value::str(prefix.to_string()));

    // suffix: ? if optional positional, ! if required named, else ""
    let suffix = if p.optional_marker && !p.named && !p.slurpy {
        "?"
    } else if p.required && p.named {
        "!"
    } else {
        ""
    };
    attrs.insert("suffix".to_string(), Value::str(suffix.to_string()));

    // twigil: extract from name
    let twigil = extract_twigil(&p.name);
    attrs.insert("twigil".to_string(), Value::str(twigil.to_string()));

    // .default: wrap default expression in a closure (Code object). A
    // parameter with no default answers the undefined `Code` type object
    // (rakudo), not a missing method — `with $param.default` must still work.
    let default_val = if let Some(ref default_expr) = p.default_expr {
        let body = vec![Stmt::Expr(*default_expr.clone())];
        synthesized_thunk("<default>", body, false)
    } else {
        Value::Package(Symbol::intern("Code"))
    };
    attrs.insert("default".to_string(), default_val);
    // `Parameter.raku` spells a literal default back (`Str :$a = "x"`).
    if let Some(Expr::Literal(lit)) = p.default_expr.as_deref() {
        attrs.insert(
            "default_raku".to_string(),
            Value::str(crate::value::raku_repr::raku_value(lit)),
        );
    }

    // .usage-name: the variable name minus sigil and twigil (rakudo: the name
    // Cro's route-URL generator uses to build a placeholder).
    let usage_name = {
        let var = variable_param(p);
        let twigil = extract_twigil(&var.name);
        var.name[twigil.len()..].to_string()
    };
    attrs.insert("usage-name".to_string(), Value::str(usage_name));

    // .constraints is always an `all()` junction of the parameter's value
    // constraints (a subset the type was nominalized away from, a literal
    // value, or the code of a `where` clause). An unconstrained parameter
    // yields the empty `all()`, which both smartmatches truely against
    // anything and autothreads a call zero times — code such as Cro's route
    // compiler relies on the latter to detect "no constraints".
    let mut constraint_items: Vec<Value> = Vec::new();
    if let Some(ref t) = p.type_constraint
        && (builtin_subset_base(t).is_some() || resolve_subset_base(t, interp).is_some())
    {
        constraint_items.push(Value::Package(Symbol::intern(t)));
    }
    if let Some(value) = p.resolved_value_constraint.clone().or_else(|| {
        p.type_constraint
            .as_deref()
            .and_then(|t| parameterization_constraint(t, interp))
    }) {
        constraint_items.push(value);
    }
    if let Some(ref lit) = p.literal_value {
        constraint_items.push(lit.clone());
    } else if let Some(ref where_expr) = p.where_constraint {
        constraint_items.push(where_expr_to_value(where_expr));
    }
    attrs.insert(
        "constraint_list".to_string(),
        Value::array(constraint_items.clone()),
    );
    attrs.insert(
        "constraints".to_string(),
        Value::junction(crate::value::JunctionKind::All, constraint_items),
    );

    if let Some(sub) = &p.sub_signature {
        attrs.insert(
            "sub-signature".to_string(),
            make_params_value_from_sig_params(sub, interp),
        );
    }

    // `.modifier` is the type-definedness smiley the declaration carried
    // (`Str:U $a` → ":U", `UInt:D $b` → ":D"), or the empty string. mutsu keeps
    // the smiley on the type-constraint string, so read it back off there.
    attrs.insert(
        "modifier".to_string(),
        Value::str(definedness_modifier(p.type_constraint.as_deref()).to_string()),
    );

    // `.sub_signature` answers a real `Signature` for a destructuring
    // parameter (`@array ($first, *@rest)` → `($first, *@rest)`), and the
    // undefined `Signature` type object otherwise (rakudo prints
    // `(Signature)`). A *named alias* chain (`:s(:$sort)`) is recorded in the
    // same `sub_signature` slot internally but is NOT a destructure — rakudo
    // reports `(Signature)` for it, so it is excluded here.
    let sub_signature_val = match &p.sub_signature {
        Some(sub) if !is_named_alias_sub_signature(p, sub) => make_signature_value(
            SigInfo {
                params: sub.clone(),
                // A callable parameter's signature (`&cmp (Pointer, Pointer
                // --> int32)`) keeps its return type: upstream NativeCall
                // marshals a callback's result from it.
                return_type: p
                    .code_signature
                    .as_ref()
                    .and_then(|cs| cs.return_type.clone()),
                param_defs: None,
                binder: None,
            },
            interp,
        ),
        _ => Value::Package(Symbol::intern("Signature")),
    };
    attrs.insert("sub_signature".to_string(), sub_signature_val);
    // `.signature_constraint` (an undocumented MOP method `static::CLI` reads,
    // maintainer-approved in #15614) answers the undefined `Signature` type
    // object for every parameter shape measured under rakudo: untyped, typed,
    // `where`, destructuring and `|c where :(...)` alike.
    attrs.insert(
        "signature_constraint".to_string(),
        Value::Package(Symbol::intern("Signature")),
    );
    attrs
}

/// The `:U` / `:D` definedness smiley trailing a type-constraint string, or
/// `""` when the parameter is untyped or carries no smiley. `:_` (explicitly
/// "either") is a modifier too and reports as written.
fn definedness_modifier(type_constraint: Option<&str>) -> &'static str {
    let Some(tc) = type_constraint else {
        return "";
    };
    // Only a trailing smiley counts; a coercion type (`Int(Str)`) or a
    // parameterized type may contain a colon elsewhere.
    if tc.ends_with(":U") {
        ":U"
    } else if tc.ends_with(":D") {
        ":D"
    } else if tc.ends_with(":_") {
        ":_"
    } else {
        ""
    }
}

/// Whether a parameter's `sub_signature` slot holds a *named alias* chain
/// (`:s(:$sort)`) rather than a destructuring sub-signature. The parser
/// records both in the same slot; only the destructure is a real
/// `.sub_signature` in rakudo.
fn is_named_alias_sub_signature(p: &SigParam, sub: &[SigParam]) -> bool {
    p.named_alias && sub.iter().all(|child| child.sub_signature.is_none())
}

/// A `Parameter`'s type as declared: its nominal `.type` plus the
/// definedness smiley `.modifier` reports (`Int:D`). `None` when `.type` is
/// not a type object.
// Cost: O(n), n = chars of the type name.
fn parameter_type_spelling(attrs: &AttrMap) -> Option<String> {
    let base = match attrs.get("type")?.view() {
        ValueView::Package(sym) => sym.resolve(),
        ValueView::CustomType(c) => c.name.resolve(),
        _ => return None,
    };
    let modifier = attrs
        .get("modifier")
        .map(Value::to_string_value)
        .unwrap_or_default();
    Some(if base.ends_with(modifier.as_str()) {
        base
    } else {
        base + &modifier
    })
}

/// Construct the `.raku` string for a Parameter instance from its attributes.
pub(crate) fn parameter_to_raku(attrs: &AttrMap) -> String {
    let mut parts = Vec::new();

    // Type constraint
    let mut type_name = parameter_type_spelling(attrs).unwrap_or_default();
    // The sigil-implied container role is not spelled out (`@x`, not
    // `Positional @x`), and `Positional[Int] @x` renders as `Int @x`.
    let sigil = attrs
        .get("sigil")
        .map(Value::to_string_value)
        .unwrap_or_default();
    let implied = match sigil.as_str() {
        "@" => Some("Positional"),
        "%" => Some("Associative"),
        "&" => Some("Callable"),
        _ => None,
    };
    if let Some(implied) = implied {
        if type_name == implied {
            type_name = String::new();
        } else if let Some(inner) = type_name
            .strip_prefix(implied)
            .and_then(|r| r.strip_prefix('['))
            .and_then(|r| r.strip_suffix(']'))
        {
            type_name = inner.to_string();
        }
    }
    if !type_name.is_empty() && type_name != "Any" && type_name != "Mu" {
        parts.push(user_facing_type_name(&type_name).into_owned());
    } else if type_name == "Mu" {
        parts.push("Mu".to_string());
    }

    // Name with sigil
    let name = attrs
        .get("name")
        .map(Value::to_string_value)
        .unwrap_or_default();
    let is_named = attrs.get("named").map(Value::truthy).unwrap_or(false);

    let prefix = attrs
        .get("prefix")
        .map(Value::to_string_value)
        .unwrap_or_default();

    let mut param_str = String::new();
    if !prefix.is_empty() {
        param_str.push_str(&prefix);
    }
    let is_capture = attrs.get("capture").map(Value::truthy).unwrap_or(false);
    let is_sigilless = !is_capture && attrs.get("sigilless").map(Value::truthy).unwrap_or(false);
    // `:key($var)`: a named parameter whose key differs from its variable name.
    let renamed_key = if is_named && prefix.is_empty() && !name.is_empty() {
        let var = name.trim_start_matches(|c: char| !c.is_alphanumeric() && c != '_');
        match attrs.get("named_names").map(Value::view) {
            Some(ValueView::Array(keys, _)) => keys
                .first()
                .map(Value::to_string_value)
                .filter(|k| !k.is_empty() && k != var),
            _ => None,
        }
    } else {
        None
    };
    if let Some(key) = renamed_key {
        // `:key($var)`, the variable keeping its sigil.
        param_str.push_str(&format!(":{key}({name})"));
    } else {
        // A slurpy hash is "named" in mutsu's model but is spelled `*%h`, not
        // `*:%h`.
        if is_named && !name.is_empty() && prefix.is_empty() {
            param_str.push(':');
        }
        // A capture is spelled `|c` (`|` alone when anonymous); it is raw
        // implicitly, so no `is raw` follows.
        if is_capture && prefix.is_empty() && !name.starts_with('|') {
            param_str.push('|');
        }
        // A sigilless parameter is spelled `\x`; likewise implicitly raw.
        if is_sigilless && !name.starts_with('\\') {
            param_str.push('\\');
        }
        param_str.push_str(&name);
    }
    // An anonymous parameter still shows the sigil it was declared with: `Int $`,
    // `@`, and the invocant's `K:D $:`. Captures (`|`) and sigilless parameters
    // carry their own spelling in `name`, so they are left alone.
    if name.is_empty() && !is_capture && !sigil.is_empty() {
        param_str.push_str(&sigil);
    }
    // An invocant is followed by the marker that makes it one: `$self:`.
    if attrs.get("invocant").map(Value::truthy).unwrap_or(false) {
        param_str.push(':');
    }

    // Optional/required suffix
    let suffix = attrs
        .get("suffix")
        .map(Value::to_string_value)
        .unwrap_or_default();
    if !suffix.is_empty() {
        param_str.push_str(&suffix);
    }

    // Traits
    let is_raw = attrs.get("raw").map(Value::truthy).unwrap_or(false);
    let is_rw = attrs.get("rw").map(Value::truthy).unwrap_or(false);
    let is_copy = attrs.get("copy").map(Value::truthy).unwrap_or(false);

    parts.push(param_str);

    if is_raw && !is_capture && !is_sigilless {
        parts.push("is raw".to_string());
    }
    if is_rw {
        parts.push("is rw".to_string());
    }
    if is_copy {
        parts.push("is copy".to_string());
    }

    // Any post-constraint (a `where` clause, a subset the type was
    // nominalized away from, a `^parameterize` value) renders as
    // `where { ... }`, as in rakudo. A literal parameter (`sub f(1)`) is
    // the exception: its constraint is the literal itself.
    let is_literal = attrs.get("literal").is_some_and(Value::truthy);
    if !is_literal
        && matches!(
            attrs.get("constraint_list").map(Value::view),
            Some(ValueView::Array(items, _)) if !items.is_empty()
        )
    {
        parts.push("where { ... }".to_string());
    }

    // Default value
    if let Some(default_val) = attrs.get("default")
        && matches!(
            default_val.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        )
    {
        if let Some(ValueView::Str(default_raku)) = attrs.get("default_raku").map(Value::view) {
            parts.push(format!("= {}", *default_raku));
        } else if name == "$_" || name == "$$_" {
            // Implicit topic parameter in a bare block defaults to OUTER::<$_>
            parts.push("= OUTER::<$_>".to_string());
        }
    }

    parts.join(" ")
}

/// For named params with aliases (:x($a), :x(:y(:z($a)))),
/// traverse the sub-signature chain to find the innermost variable name.
fn resolve_inner_display_name(p: &SigParam) -> String {
    fn traverse(params: &Option<Vec<SigParam>>) -> Option<String> {
        let subs = params.as_ref()?;
        if subs.len() != 1 {
            return None;
        }
        let inner = &subs[0];
        // If this inner param also has named aliases, recurse deeper
        if !inner.named_names.is_empty()
            && let Some(deeper) = traverse(&inner.sub_signature)
        {
            return Some(deeper);
        }
        // Return the sigiled name of the innermost param
        if inner.name.is_empty() || inner.is_capture || inner.sigilless {
            Some(inner.name.clone())
        } else {
            Some(format!("{}{}", inner.sigil, inner.name))
        }
    }
    traverse(&p.sub_signature).unwrap_or_else(|| format!("{}{}", p.sigil, p.name))
}

/// Extract twigil from a parameter name like `$!x` → `!`, `$.x` → `.`, `$*x` → `*`.
/// Also handles names without sigils like `*a` (from SigParam where sigil is stripped).
fn extract_twigil(name: &str) -> &str {
    // Name may start with sigil ($, @, %, &) followed by optional twigil
    let after_sigil = if name.starts_with('$')
        || name.starts_with('@')
        || name.starts_with('%')
        || name.starts_with('&')
    {
        &name[1..]
    } else {
        // SigParam names have sigil stripped — check the name directly
        name
    };
    if after_sigil.starts_with('!') {
        "!"
    } else if after_sigil.starts_with('.') {
        "."
    } else if after_sigil.starts_with('*') {
        "*"
    } else if after_sigil.starts_with('^') {
        "^"
    } else if after_sigil.starts_with('?') {
        "?"
    } else {
        ""
    }
}

/// One `Parameter` instance for a single declared parameter. Used at declaration
/// time to hand a custom parameter trait (`:$x is query`) to `trait_mod:<is>`.
pub(crate) fn make_parameter_value_from_param_def(
    p: &ParamDef,
    interp: Option<&dyn SubsetBases>,
) -> Value {
    sig_param_to_parameter_instance(&param_def_to_sig_param(p), interp)
}

/// Extract SigInfo from a Signature Instance value.
pub(crate) fn extract_sig_info(val: &Value) -> Option<SigInfo> {
    if let ValueView::Instance { class_name, id, .. } = val.view() {
        if class_name != crate::sym!("Signature") {
            return None;
        }
        if let Some(info) = lookup_sig_info(id) {
            return Some(info);
        }
        // Legacy signature (no structured data)
        return Some(SigInfo {
            params: Vec::new(),
            return_type: None,
            param_defs: None,
            binder: None,
        });
    }
    None
}

/// A signature as rakudo's `.gist` writes it, without the `:` of its code form
/// (`(Int $i;; Str :$s)`), e.g. for the candidate list of an ambiguity error.
// Cost: O(p), p = parameters.
pub(crate) fn signature_gist(info: &SigInfo) -> String {
    let code = render_signature(info);
    code.strip_prefix(':').unwrap_or(&code).to_string()
}

/// Render a signature as Raku code.
fn render_signature(info: &SigInfo) -> String {
    if info.params.is_empty() && info.return_type.is_none() {
        return ":()".to_string();
    }
    // Build params string with ;; separators for multi-invocant boundaries
    let mut parts = Vec::new();
    let mut prev_multi_invocant = true;
    for p in &info.params {
        if prev_multi_invocant && !p.multi_invocant {
            // Insert ;; separator
            parts.push(";;".to_string());
        }
        parts.push(render_param(p));
        prev_multi_invocant = p.multi_invocant;
    }
    // Join: items separated by ", " but ;; stands alone
    let mut params_str = String::new();
    for (i, part) in parts.iter().enumerate() {
        if i > 0 {
            if part == ";;" {
                // ;; replaces the comma
            } else if parts[i - 1] == ";;" || parts[i - 1].as_bytes().ends_with(b"::") {
                // After `;;` or an invocant's `Type $name::` marker, raku uses
                // a plain space rather than a comma before the next param.
                params_str.push(' ');
            } else {
                params_str.push_str(", ");
            }
        }
        params_str.push_str(part);
    }
    if let Some(ref ret) = info.return_type {
        let ret = user_facing_type_name(ret);
        if params_str.is_empty() {
            // Raku keeps the ` --> ` arrow spaced even with no parameters, so an
            // empty positional list renders as `:( --> Int)` (leading space),
            // not `:(--> Int)`.
            format!(":( --> {})", ret)
        } else {
            format!(":({} --> {})", params_str, ret)
        }
    } else {
        format!(":({})", params_str)
    }
}

fn render_param(p: &SigParam) -> String {
    let mut result = String::new();
    // A `::T` capture is rendered before the nominal type, with its own
    // trailing space — rakudo prints `(::T  $x)` for `sub f(::T $x)`, i.e. the
    // capture, a space, the (empty) type, a space, the target.
    let capture = |result: &mut String| {
        if let Some(ref tc) = p.type_capture {
            result.push_str("::");
            result.push_str(tc);
            result.push(' ');
            // The nominal-type slot is rendered next and is empty when the
            // parameter is a capture only; rakudo still emits its separator, so
            // `sub f(::T $x)` gists as `(::T  $x)`, with two spaces.
            if p.type_constraint.is_none() {
                result.push(' ');
            }
        }
    };

    // Invocant parameter: rendered as `TypeName $name::` (e.g., `B $self::`),
    // with an anonymous `$` standing in for an implicit/unnamed invocant
    // (`C $::`) -- raku only shows a name when the user wrote one explicitly.
    if p.is_invocant {
        capture(&mut result);
        if let Some(ref tc) = p.type_constraint {
            result.push_str(&user_facing_type_name(tc));
            result.push(' ');
        }
        result.push(p.sigil);
        if !p.name.is_empty() {
            result.push_str(&p.name);
        }
        result.push_str("::");
        return result;
    }

    if p.is_capture {
        // An explicit nominal type other than the default `Any` is shown, so
        // a generated proto's `(;; Mu |)` keeps its `Mu`.
        if let Some(ref tc) = p.type_constraint
            && tc != "Any"
        {
            result.push_str(&user_facing_type_name(tc));
            result.push(' ');
        }
        result.push('|');
        if !p.name.is_empty() {
            result.push_str(&p.name);
        }
        // Capture sub-signature: |a ($a)
        if let Some(ref sub) = p.sub_signature {
            let sub_parts: Vec<String> = sub.iter().map(render_param).collect();
            result.push_str(&format!(" ({})", sub_parts.join(", ")));
        }
        return result;
    }

    // Sigilless (backslash) parameters
    if p.sigilless {
        capture(&mut result);
        if let Some(ref tc) = p.type_constraint {
            result.push_str(&user_facing_type_name(tc));
            result.push(' ');
        }
        result.push('\\');
        if !p.name.is_empty() {
            result.push_str(&p.name);
        }
        // Raw by construction: rakudo renders no explicit `is raw` on it
        // (`:(\x is raw).raku` is `:(\x)`).
        for t in p.traits.iter().filter(|t| *t != "raw") {
            result.push_str(" is ");
            result.push_str(t);
        }
        if p.where_constraint.is_some() {
            result.push_str(" where { ... }");
        }
        if p.has_default {
            result.push_str(" = ...");
        }
        return result;
    }

    if p.double_slurpy {
        result.push_str("**");
    } else if p.slurpy {
        result.push('*');
    }

    // Type constraint comes before the named marker: `Any :$x` not `:Any $x`
    capture(&mut result);
    if p.named {
        if let Some(ref tc) = p.type_constraint {
            result.push_str(&user_facing_type_name(tc));
            result.push(' ');
        }
        result.push(':');
    } else if let Some(ref tc) = p.type_constraint {
        result.push_str(&user_facing_type_name(tc));
        result.push(' ');
    }

    // Named param with alias sub-signature: :name(sub-sig)
    if p.named
        && !p.name.is_empty()
        && let Some(sub) = p.sub_signature.as_ref()
    {
        let sub_parts: Vec<String> = sub.iter().map(render_param).collect();
        result.push_str(&p.name);
        result.push('(');
        result.push_str(&sub_parts.join(", "));
        result.push(')');
        // Outer sub-signature after alias: :x($r) (Str $g, Any $i)
        if let Some(ref outer) = p.outer_sub_signature {
            let outer_parts: Vec<String> = outer.iter().map(render_param).collect();
            result.push_str(&format!(" ({})", outer_parts.join(", ")));
        }
    } else {
        result.push(p.sigil);
        if !p.name.is_empty() {
            // The `^` of a placeholder (`{ $^a }`) is declaration syntax, not
            // part of the parameter's name: raku renders that block's signature
            // as `-> $a { ... }`. `SigParam.name` keeps the twigil (the twigil
            // probe above reads it off the name), so drop it here.
            result.push_str(p.name.strip_prefix('^').unwrap_or(&p.name));
        }

        if let Some(ref sub) = p.sub_signature {
            let sub_parts: Vec<String> = sub.iter().map(render_param).collect();
            result.push_str(&format!(" ({})", sub_parts.join(", ")));
        }
    }

    if let Some(ref cs) = p.code_signature {
        let inner = render_signature(cs);
        result.push_str(&inner);
    }

    if p.optional_marker && !p.slurpy && !p.named {
        result.push('?');
    } else if p.required && p.named {
        result.push('!');
    }

    for t in &p.traits {
        result.push_str(" is ");
        result.push_str(t);
    }

    // rakudo never prints the constraint's source: any `where` clause is
    // `where { ... }`, between the traits and the default.
    if p.where_constraint.is_some() {
        result.push_str(" where { ... }");
    }

    // Rakudo renders a literal default as its value (`= 5`), a type
    // object as its name (`= Int`) and any other default, which runs as
    // code, as `= Code.new`. Leaving the default out made the rendering
    // rebuild a required parameter (`:(@a = [2]).raku.EVAL`).
    if let Some(ref de) = p.default_expr
        && let Expr::Literal(lit) = de.as_ref()
    {
        result.push_str(" = ");
        result.push_str(&crate::value::raku_repr::raku_value(lit));
    } else if p.name == "_"
        && let Some(Expr::Var(name)) = p.default_expr.as_deref()
        && name == "$_"
    {
        // A bare block's synthetic topic parameter defaults to the outer topic.
        result.push_str(" = OUTER::<$_>");
    } else if let Some(Expr::BareWord(name)) = p.default_expr.as_deref()
        && name.starts_with(|c: char| c.is_ascii_uppercase())
    {
        result.push_str(" = ");
        result.push_str(name);
    } else if p.default_expr.is_some() {
        result.push_str(" = Code.new");
    }

    result
}

/// Convert a where-constraint expression to a runtime Value.
/// For block constraints `{ ... }`, creates a Sub.
/// For type-name constraints like `Int`, creates a Package.
fn where_expr_to_value(expr: &Expr) -> Value {
    match expr {
        Expr::AnonSub { body, is_rw, .. } => {
            // Block constraint: { $_ % 2 == 0 }
            // Create a Sub with no explicit params — $_ is handled implicitly
            synthesized_thunk("<anon>", body.clone(), *is_rw)
        }
        Expr::BareWord(name) => {
            // Type constraint like `Int`, `Str`, etc.
            Value::Package(Symbol::intern(name))
        }
        _ => {
            // Fallback: wrap in a thunk. A `where * > 43` constraint is a
            // WhateverCode, which the thunk must APPLY to the topic rather than
            // return as a value (a returned code object is always truthy).
            let body = if matches!(expr, Expr::WhateverCurry(..)) {
                Expr::CallOn {
                    target: Box::new(expr.clone()),
                    args: vec![Expr::Var("_".to_string())],
                }
            } else {
                expr.clone()
            };
            let body = vec![Stmt::Expr(body)];
            synthesized_thunk("<constraints>", body, false)
        }
    }
}

#[cfg(test)]
mod registry_lifetime_tests {
    use super::*;

    fn registered(id: u64) -> bool {
        lookup_sig_info(id).is_some()
    }

    #[test]
    fn a_dropped_signature_frees_its_sig_info() {
        let value = make_signature_value_with_owner(SigInfo::default(), None, None);
        let ValueView::Instance { id, .. } = value.view() else {
            panic!("a Signature is an instance");
        };
        assert!(registered(id));
        drop(value);
        assert!(!registered(id), "the last holder's death frees the SigInfo");
    }

    #[test]
    fn a_deep_copy_keeps_the_sig_info_until_it_dies_too() {
        let value = make_signature_value_with_owner(SigInfo::default(), None, None);
        let ValueView::Instance { id, attributes, .. } = value.view() else {
            panic!("a Signature is an instance");
        };
        let copy = (*attributes).clone();
        drop(value);
        assert!(registered(id), "the copy still reads the SigInfo");
        drop(copy);
        assert!(!registered(id));
    }
}

#[cfg(test)]
mod literal_target_tests {
    use super::*;
    use crate::ast::ParamDef;

    #[test]
    fn a_literal_parameter_is_marked_by_its_target_not_its_name() {
        let mut literal = ParamDef::blank("x".to_string());
        literal.make_literal(Value::int(1));
        let sp = param_def_to_sig_param(&literal);
        assert_eq!(sp.target, crate::ast::ParamTarget::Literal);
        // A variable that happens to execute under the placeholder name is
        // not a literal: only the target says so.
        let mut variable = ParamDef::blank("x".to_string());
        variable.name = crate::ast::LITERAL_PARAM.to_string();
        let named = param_def_to_sig_param(&variable);
        assert_eq!(named.target, crate::ast::ParamTarget::Variable);
        let attrs = build_parameter_attrs(&sp, None);
        assert!(attrs.get("literal").is_some_and(Value::truthy));
    }
}
