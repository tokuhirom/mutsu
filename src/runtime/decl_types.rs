//! Declaration-metadata types for the class/role/method object model —
//! `ClassDef`/`RoleDef`/`RoleCandidateDef`/`SubsetDef`/`MethodDef` and the
//! dispatch-frame helpers (`MethodDispatchFrame`/`WrapDispatchFrame`,
//! `ProtoMethodCtx`).
//!
//! Extracted verbatim from `runtime/mod.rs` (2026-07-21 hygiene re-slim).
//! Previously module-private structs/fields are widened to `pub(crate)` so the
//! sibling `class`/`dispatch`/`registration` modules keep their direct field
//! access; the whole set is re-exported from `runtime` via
//! `pub(crate) use self::decl_types::*`.

use super::ClassAttributeDef;
use crate::ast::{Expr, FunctionDef, ParamDef, Stmt};
use crate::value::Value;
use crate::value::ValueMap;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

#[derive(Debug, Clone, Default)]
pub(crate) struct ClassDef {
    pub(crate) parents: Vec<String>,
    /// The declared attributes; a built-in exception class declares its
    /// table ones on first access (`class_attributes`).
    pub(crate) attributes: super::class_attributes::ClassAttributes,
    pub(crate) attribute_types: HashMap<String, String>, // attr_name -> type constraint
    pub(crate) attribute_smileys: HashMap<String, String>, // attr_name -> smiley ("D", "U", "_")
    pub(crate) attribute_built: HashMap<String, crate::ast::BuiltTrait>,
    /// Attributes declared with NativeCall's `HAS` scope — stored *by value*
    /// inside the enclosing `is repr('CStruct')` class instead of as a pointer
    /// to the member (`runtime::cstruct_layout`). Empty for every ordinary
    /// class.
    pub(crate) embedded_attributes: HashSet<String>,
    pub(crate) native_methods: HashSet<String>,
    pub(crate) mro: std::sync::Arc<[crate::symbol::Symbol]>,
    /// Attribute var names (e.g. "!foo") that have `handles *` wildcard delegation.
    pub(crate) wildcard_handles: Vec<String>,
    /// Class-level attributes declared with `our $.x` or `my $.x` (shared across instances).
    /// Maps attribute name to its current value.
    pub(crate) class_level_attrs: ValueMap,
}

#[derive(Debug, Clone)]
pub(crate) struct RoleDef {
    pub(crate) attributes: Vec<ClassAttributeDef>,
    /// Attribute names in [`Self::attributes`] declared with an `is built`
    /// trait, mapping to the trait's `:bind` flag -- the same information
    /// [`super::decl_types::ClassDef::attribute_built`] carries for a class's
    /// own attributes, mirrored here so a role attribute's `is built(:bind)`
    /// (e.g. the core `X::Wrapper` role's `has Mu $!exception is required is
    /// built(:bind)`) is not silently dropped on composition (#8573):
    /// without it, a composing class never learns to bind that attribute
    /// from a same-named constructor argument, so `Type.new(exception =>
    /// $x)` left `$!exception` undefined.
    pub(crate) attribute_built: HashMap<String, crate::ast::BuiltTrait>,
    /// The methods by name, in the order the role's body declares them.
    pub(crate) methods: super::declared_map::DeclaredMap<Vec<MethodDef>>,
    pub(crate) is_stub_role: bool,
    /// The variables the body's code names (`CompiledRoleDeclPlan::named`).
    pub(crate) named: std::sync::Arc<[crate::symbol::Symbol]>,
    /// The representation `is repr<...>` names, which a pun of the role has.
    pub(crate) repr: Option<String>,
    pub(crate) is_hidden: bool,
    /// Captured environment for evaluating attribute defaults in closures.
    /// Shared, not owned: the role's own copy and every attribute default
    /// it hands to a composing class point at the one flattened scope, so
    /// cloning a `RoleDef` or an attribute list never copies the map.
    pub(crate) captured_env: Option<crate::env_capture_view::CapturedScope>,
    /// Attribute var names (e.g. "!foo") that have `handles *` wildcard delegation.
    pub(crate) wildcard_handles: Vec<String>,
    /// The arguments each role this one composes, directly or through another,
    /// was given (`role R does P[5]`), by the composed role's name. That
    /// role's body reads its parameters from them when it runs.
    pub(crate) ancestor_arguments: Vec<(String, super::registration_role_arguments::RoleArguments)>,
    /// Unique identifier for this role definition instance, used to distinguish
    /// different lexical roles with the same name.
    pub(crate) role_id: u64,
    /// Attribute conflicts detected during role-to-role composition.
    /// Each entry is (attr_name, declaring_role, conflicting_role).
    pub(crate) attribute_conflicts: Vec<(String, String, String)>,
    /// Attribute names declared directly in this role's body (not inherited
    /// via `does`). Used to disambiguate diamond composition (where the same
    /// attribute reaches via two paths from a shared ancestor) from a real
    /// attribute conflict.
    pub(crate) own_attribute_names: HashSet<String>,
    /// Precompiled per-statement mirror of the role body's non-declaration
    /// statements (ADR-0019 D8-1), copied from
    /// `CompiledRoleDeclPlan::deferred_body_ops` at registration. Every
    /// consumer site runs each op's precompiled `chunk` (falling back to its
    /// `raw` statement for the `TokenRule` carve-out) — the raw-`Stmt` vec
    /// this used to mirror (`deferred_body_stmts`) was dropped in D8-4 once
    /// D8-2 made every execution site read this field instead.
    pub(crate) deferred_body: std::sync::Arc<[crate::opcode::DeferredBodyOp]>,
    /// The declaring scope's shared cells for the variables the body's `:=`
    /// declarations bind (`role R { my $w := $z }`), keyed by their env name.
    /// `deferred_body` runs at composition, in the COMPOSING scope, where the
    /// name may denote another variable (or none); each composition run puts
    /// these cells in scope for the body so the bind reaches the declaration
    /// site's variable (#11087). Set by the role registration op.
    pub(crate) body_bind_cells: Vec<(crate::symbol::Symbol, Value)>,
    /// The file this role's body was WRITTEN in (`None` = the main script).
    ///
    /// `deferred_body` is re-run at every composition, from the composing
    /// scope, so the ambient `?FILE` there names the composer's file, not the
    /// role's. Anything the body registers -- above all a nested `my class`,
    /// whose methods record `current_source_file()` -- would then claim to
    /// have been declared in the composing compunit. That misattributes
    /// backtraces and, since GH #7558, breaks compunit-scoped resolution: a
    /// nested class's method could not reach its own module's private
    /// routines. Both composition runners restore this around the body.
    pub(crate) decl_file: Option<String>,
    /// Unknown lowercase trait names deferred for custom `trait_mod:<is>` dispatch.
    pub(crate) deferred_custom_traits: Vec<String>,
    /// Role-method parameter type constraints that `role_body_method_decl`
    /// accepted optimistically at registration time because the role body
    /// has a `use` of a module not yet loaded (the module MIGHT supply the
    /// type) -- see the long comment on that check in
    /// `registration_role_method.rs`. Re-validated by
    /// `compose_role_into_class` once this role's own deferred body (which
    /// runs its `use` statements) has actually executed: a name that still
    /// does not resolve is a genuine typo, not a not-yet-loaded type, and is
    /// reported as `X::Parameter::InvalidType` instead of silently
    /// vanishing along with the method that named it (#8083).
    pub(crate) pending_param_type_checks: Vec<PendingRoleParamTypeCheck>,
}

impl RoleDef {
    /// Whether the role's own body declares `proto method NAME`.
    // Cost: O(n), n = statements of the role body that run at composition.
    pub(crate) fn declares_proto_method(&self, method: &str) -> bool {
        self.deferred_body.iter().any(|op| {
            matches!(&op.raw, crate::ast::Stmt::ProtoDecl { name, is_method: true, .. }
                if name.as_str() == method)
        })
    }
}

/// One entry of [`RoleDef::pending_param_type_checks`]: a role-method
/// parameter type constraint whose resolvability could not be decided at
/// role-registration time because a module the role body `use`s had not
/// loaded yet.
#[derive(Debug, Clone)]
pub(crate) struct PendingRoleParamTypeCheck {
    /// The constraint exactly as written (e.g. `TotallyBogusTypeName:U`),
    /// used verbatim in the `X::Parameter::InvalidType` message if the
    /// re-check still fails.
    pub(crate) tc: String,
    /// `tc` with any definedness smiley, coercion, and parameterization
    /// stripped -- the name actually looked up in the type registry.
    pub(crate) tc_base: String,
    /// Enclosing-package prefixes of the declaring role, tried against
    /// `tc_base` the same way `role_body_method_decl` tries them the first
    /// time (a sibling type declared in an enclosing package may only now
    /// be visible too).
    pub(crate) enclosing_prefixes: Vec<String>,
}

#[derive(Debug, Clone)]
pub(crate) struct RoleCandidateDef {
    pub(crate) type_params: Vec<String>,
    pub(crate) type_param_defs: Vec<ParamDef>,
    pub(crate) role_def: RoleDef,
    /// Parent classes/roles declared via `is` on this candidate.
    pub(crate) parents: Vec<String>,
    /// Language version (e.g. "6.c") captured at registration time.
    pub(crate) language_version: String,
}

#[derive(Debug, Clone)]
pub(crate) struct SubsetDef {
    pub(crate) base: String,
    pub(crate) predicate: Option<Expr>,
    pub(crate) version: String,
    /// The package the `subset` was declared in (e.g. `"C"` for a `subset`
    /// inside `class C { ... }`). Raku closes a `where` predicate over its
    /// declaration scope, so the predicate must be compiled and run as if
    /// still lexically inside this package — otherwise a class-nested symbol
    /// the predicate references (a grammar/class declared alongside it) is
    /// only visible when the predicate happens to run from a method already
    /// on that class (see #8003).
    ///
    /// Interned once at registration: a type check enters the package on
    /// every predicate run.
    pub(crate) decl_package_sym: crate::symbol::Symbol,
    /// The compilation unit the `subset` was declared in. A subset that
    /// reuses a core type's name (`subset Int ...`) shadows the core type in
    /// that unit's code only, not in a module's (#19013).
    pub(crate) decl_unit: crate::symbol::Symbol,
    /// Whether the predicate is a block or one-parameter lambda with no
    /// placeholder of its own, and so runs inline with its value bound
    /// (see `type_matches_value`). A property of the predicate alone, so it
    /// is decided here instead of by an AST walk on every check.
    pub(crate) predicate_inline: bool,
    /// The inline predicate's body when it is one comparison of the value
    /// against an integer literal (`where * < 100`), which a type check
    /// answers without running the body (`crate::predicate_shape`).
    pub(crate) predicate_int_compare: Option<crate::predicate_shape::TopicIntCompare>,
    /// The predicate as a closure built at the declaration site, when it
    /// refers to outer lexicals (`my $n; subset C where { $n++; True }`).
    /// Such a predicate must run over its declaring scope's variables: run
    /// inline against the checking frame's env, its writes were lost and its
    /// reads saw whatever that frame held under the name (#10868).
    pub(crate) predicate_closure: Option<Value>,
    /// The predicate as a callable value for `.^refinement`, built at the
    /// declaration (a non-code predicate is wrapped as `{ $_ ~~ PRED }`).
    /// Unlike `predicate_closure` its presence does not change how the type
    /// check runs. `None` for a subset with no `where` clause.
    pub(crate) refinement: Option<Value>,
    /// A `my subset` with a declaration-site identity (ADR-0047): its bare
    /// registry key stands in for whichever scope declared it last, so a
    /// later `my subset` of the name may take the key, while a package
    /// subset's may not (#18217, #16099).
    pub(crate) lexical: bool,
}

#[derive(Debug, Clone)]
pub(crate) struct MethodDef {
    /// The source declaration's immutable metadata for its initializer value.
    pub(crate) value_prototype: Option<std::sync::Arc<crate::value::RoutinePrototype>>,
    /// Package containing the method declaration lexically. This can differ
    /// from the owning class for an explicitly qualified class declaration.
    ///
    /// Interned: every method dispatch pushes it into the `RoutineFrame`
    /// (`push_method_routine_with_location` takes `Symbol`s), and re-interning
    /// the same package name there is a thread-local round trip plus a string
    /// hash on a path that runs per call. Registration already knows the name,
    /// so the intern is paid once, where the declaration is read.
    pub(crate) lexical_package: crate::symbol::Symbol,
    /// Import sets visible at the declaration site, outermost first.
    /// Deferred compilation must retain them for bare calls in the body.
    pub(crate) lexical_import_chain: std::sync::Arc<[crate::symbol::Symbol]>,
    pub(crate) params: std::sync::Arc<Vec<String>>,
    pub(crate) param_defs: std::sync::Arc<Vec<ParamDef>>,
    /// Method body AST. Wrapped in Arc to make MethodDef clones O(1) since
    /// the body is never mutated after construction and can be large.
    pub(crate) body: std::sync::Arc<Vec<Stmt>>,
    pub(crate) is_rw: bool,
    /// `is raw` trait. Read together with `is_rw` and a `return-rw` anywhere in
    /// the body by `Interpreter::method_is_rw_capable` — the method half of the
    /// one rw-capability oracle `routine_is_rw_capable` states for a `sub`
    /// (ADR-0067 slice 2).
    pub(crate) is_raw: bool,
    pub(crate) is_private: bool,
    pub(crate) is_multi: bool,
    pub(crate) is_my: bool,
    /// Role where this method was originally declared when composed into a class.
    pub(crate) role_origin: Option<String>,
    /// The deepest/original role where this method was first defined (for diamond detection).
    pub(crate) original_role: Option<String>,
    pub(crate) return_type: Option<String>,
    pub(crate) compiled_code: Option<std::sync::Arc<crate::opcode::CompiledCode>>,
    /// Compiled functions produced while compiling this method's body — e.g. a
    /// `sub` declared inside the method. Without this, a nested sub's compiled
    /// routine key resolves against an empty table at call time and every
    /// dispatch site substitutes `CompiledFns::default()`, so the plan-derived
    /// def can never register body-less (ADR-0019 C6e-3c).
    pub(crate) compiled_fns: Option<std::sync::Arc<crate::opcode::CompiledFns>>,
    /// Delegation info: (attribute_var_name, target_method_name).
    /// When set, the method forwards the call (with all args) to the named method
    /// on the object stored in the given attribute.
    pub(crate) delegation: Option<(String, String)>,
    /// `is default` trait — this candidate is preferred when multi dispatch ties.
    pub(crate) is_default: bool,
    /// `is DEPRECATED` message: None = not deprecated.
    pub(crate) deprecated_message: Option<String>,
    /// Whether this is a submethod (not inherited by subclasses).
    pub(crate) is_submethod: bool,
    /// Whether this method is omitted by `Backtrace.next-interesting-index`.
    pub(crate) is_hidden_from_backtrace: bool,
    /// Captured lexical environment for a method. This is populated for a method
    /// installed via `.^add_method` with a closure literal and for a class method
    /// declared inside a routine. In both cases, the plain body+compiled-code
    /// `MethodDef` would otherwise drop the defining scope. Method dispatch and
    /// candidate matching overlay these bindings so body reads and declaration-
    /// time parameter expressions resolve lexically.
    pub(crate) captured_env: Option<crate::env::Env>,
    /// For a method of a lexical class declared in a routine, the cell its
    /// capture lives in once the class is kept across entries (ADR-17639 D1).
    /// When present it supersedes `captured_env`; read the capture through
    /// [`MethodDef::capture_env`].
    pub(crate) capture_cell: Option<std::sync::Arc<super::SiteCaptureCell>>,
    /// Source file the method body was declared in (None = main script or a
    /// synthetic/native method with no real source). Flows into the pushed
    /// `RoutineFrame::def_file` at call time (`push_method_routine_with_location`),
    /// mirroring `FunctionDef::source_file` for subs and `SubData::source_file`
    /// for closures — without it, `executing_source_file()`'s frame walk always
    /// fell through past a method frame (which never carried a `def_file`) to
    /// the dynamically-scoped `?FILE`, misattributing `callframe(N).file` for
    /// any method defined in a `use`d module (see
    /// `news/2026-08/method-frame-def-file.md`).
    pub(crate) source_file: Option<String>,
    /// Role type-parameter bindings for THIS composed candidate (`T => Int`),
    /// stamped by `compose_role_into_class` when a parameterized role is
    /// composed. Injected into the body env at dispatch in preference to the
    /// per-class `Registry::class_role_param_bindings` map, which is
    /// last-write-wins when the same role is composed twice with different
    /// type args (`does R[Int] does R[Str]` — both candidates' bodies must
    /// see their OWN `T`, not whichever composition ran last). `None` for
    /// methods not composed from a parameterized role.
    pub(crate) role_param_bindings: Option<std::sync::Arc<Vec<(String, Value)>>>,
    /// For a method the parser hoisted out of a nested block of its package
    /// body, the per-body index its block files the lexical capture under
    /// (`CompiledMethodDecl::nested_capture_index`). A role's body runs again
    /// at every composition, so its methods carry this into the composing
    /// class to receive that composition's capture.
    pub(crate) nested_capture_index: Option<u32>,
    /// The readonly marks of the frame this method's declaration registered
    /// in, so method entry can undo a caller's same-named readonly parameter
    /// on an outer variable the body writes (#11054). `None` (synthetic
    /// methods) leaves the registry alone. See
    /// `Interpreter::reconcile_captured_readonly`.
    pub(crate) captured_readonly: Option<crate::value::CapturedReadonly>,
    /// The parameter names and source file above, interned on first dispatch
    /// (see [`super::method_def_syms`]).
    pub(crate) syms: super::method_def_syms::MethodDefSyms,
    /// The method's composition cell (ADR-11827 §2.4): the one `Method` code
    /// object its declaration's traits ran on. Every method object a lookup
    /// builds for this def, and every clone of the def a role composition
    /// copies, shares it.
    pub(crate) routine_cell: crate::value::RoutineCell,
    /// The declaration-order stamp of the `augment` that added this candidate
    /// to its class; 0 for a candidate declared with the class. A subclass
    /// whose own multi dispatcher was composed before the `augment` does not
    /// see it (`Registry::frozen_dispatchers`, #16049).
    pub(crate) augment_epoch: u64,
}

/// Invocant context for an active `proto method` `{*}` dispatch.
#[derive(Debug, Clone)]
pub(crate) struct ProtoMethodCtx {
    pub(crate) invocant: Value,
    /// The class `{*}` looks for candidates from: the invocant's, or an
    /// ancestor when `callsame`, `.*m` or `.Parent::m` reached its proto.
    pub(crate) receiver_class: crate::symbol::Symbol,
    /// The caller's `pending_call_arg_sources` as seen at the original call
    /// site, captured before the proto body runs. `{*}` restores it so the
    /// multi-candidate selection can still tell that an argument came from a
    /// writable variable — an `is rw` candidate is otherwise unmatchable
    /// through a `proto method f(|) {*}` (the proto's own signature declares no
    /// rw parameter, so `proto_rw_redispatch_args` rebuilds nothing).
    pub(crate) call_arg_sources: Option<Vec<Option<String>>>,
}

/// One active proto body: the frame a `{*}` dispatches from (#10746).
///
/// A `{*}` is resolved from the dynamic call chain, not from where it is
/// written: it reaches the innermost proto frame only when no routine that has
/// a dispatcher of its own -- a method call (`method_depth`), a multi
/// candidate or a wrapper (a deferral frame with a later `dispatch_token`) --
/// sits between that proto body and the `{*}`. A plain `sub` or a block is
/// transparent. See `Interpreter::resolve_onlystar`.
#[derive(Debug, Clone)]
pub(crate) struct ProtoDispatchFrame {
    pub(crate) name: String,
    /// The proto's original arguments, which `{*}` redispatches with.
    pub(crate) args: Vec<Value>,
    /// `Some` for a `proto method` body: `{*}` then redispatches to a multi
    /// *method* candidate on the invocant rather than a proto sub candidate.
    pub(crate) method_ctx: Option<ProtoMethodCtx>,
    /// The push-order token minted when the proto body was entered; a
    /// multi/wrap deferral frame with a higher token was entered after it.
    pub(crate) dispatch_token: u64,
    /// `Interpreter::method_call_depth` when the proto body was entered.
    pub(crate) method_depth: u32,
    /// `Some` for a proto run by a captured-candidate dispatcher value
    /// (`wk::multi_dispatch_proto`): `{*}` redispatches to that value's
    /// candidates, not to the family its name finds in the registry.
    pub(crate) dispatcher: Option<Value>,
    /// A `{*}`-only proto run with no body of its own: `current_code` at the
    /// dispatch is the caller's code, not a proto body's.
    pub(crate) bodyless: bool,
    /// The proto call's literal-argument mask
    /// ([`CallSite::literal_native_args`](crate::runtime::CallSite)), which
    /// `{*}` re-dispatch ranks the candidates with: the `{*}` term is a call
    /// of its own with no arguments, so it cannot hand the proto call's mask
    /// on (ADR-21711 E1).
    pub(crate) literal_native_args: u32,
}

/// The deferral chain of a `multi_dispatch_stack` frame: the candidates
/// `callsame`/`nextsame`/`nextcallee` may still defer to.
///
/// This is a *view* over the shared, per-generation candidate list
/// (`MultiCandidateList`, memoized by `resolve_all_multi_candidates_cached_sym`)
/// rather than a private `Vec` of its own. `push_multi_dispatch_frame_*` runs on
/// every call of a `multi` with two or more candidates, and materializing
/// "every candidate except the winner" there cost one allocation plus N `Arc`
/// clones per call — the last O(candidates) step on the ordinary call path,
/// which the overwhelming majority of calls never read (#8727). Building the
/// view instead is O(1): the winner is skipped lazily by body fingerprint, and
/// advancing the chain moves `next` instead of copying a tail.
///
/// Indices handed out by [`MultiRemaining::iter`] and consumed by
/// [`MultiRemaining::advanced_past`] are absolute positions in `all`, so
/// `advanced_past(i)` yields exactly the same sequence the old
/// `candidates[i + 1..].to_vec()` did.
#[derive(Debug, Clone)]
pub(crate) struct MultiRemaining {
    /// The family's full candidate list, in dispatch order.
    all: super::MultiCandidateList,
    /// Index into `all` of the first candidate still available.
    next: usize,
    /// Body fingerprint of the candidate currently running. It is skipped
    /// wherever it occurs in `all` — the eager filter this replaces dropped
    /// *every* candidate sharing the winner's fingerprint, not just the first.
    skip_fp: Option<u64>,
    /// The arguments of the call that started the chain, once a `nextwith` or
    /// `callwith` has replaced them: they still say which candidates the chain
    /// visits (`redispatch_candidates`).
    selected_by: Option<Arc<Vec<crate::value::Value>>>,
}

thread_local! {
    /// Shared empty candidate list, so `MultiRemaining::empty` (the
    /// single-candidate frame, pushed on every call of a one-candidate multi)
    /// allocates nothing.
    static EMPTY_MULTI_CANDIDATES: super::MultiCandidateList = Arc::new(Vec::new());
}

/// A class-level attribute a role declares, kept until a class composes it.
#[derive(Clone)]
pub(crate) struct RoleClassLevelAttr {
    pub(crate) sigil: char,
    pub(crate) scalar: super::class_scoped_accessor::ClassLevelScalar,
    /// The written initializer.
    pub(crate) initializer: Option<crate::opcode::DeclTraitArg>,
}

impl MultiRemaining {
    /// A chain with nowhere to defer to: still a dispatcher (so `nextsame` is
    /// legal and Nil-valued), just with no next candidate.
    pub(crate) fn empty() -> Self {
        Self {
            all: EMPTY_MULTI_CANDIDATES.with(Arc::clone),
            next: 0,
            skip_fp: None,
            selected_by: None,
        }
    }

    /// A chain over the shared candidate list, skipping the running candidate.
    pub(crate) fn new(all: super::MultiCandidateList, skip_fp: Option<u64>) -> Self {
        Self {
            all,
            next: 0,
            skip_fp,
            selected_by: None,
        }
    }

    /// A chain over a list this caller owns (the proto-candidate and
    /// Callable-value paths, which build their own ordering).
    pub(crate) fn from_vec(all: Vec<Arc<FunctionDef>>, skip_fp: Option<u64>) -> Self {
        Self::new(Arc::new(all), skip_fp)
    }

    /// The still-available candidates, each with its absolute index in `all`.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (usize, &Arc<FunctionDef>)> {
        let skip_fp = self.skip_fp;
        self.all
            .iter()
            .enumerate()
            .skip(self.next)
            .filter(move |(_, c)| Some(c.body_fingerprint()) != skip_fp)
    }

    /// The candidate the call selected, while the chain has not deferred past
    /// it: the one whose frame is running.
    // Cost: O(c), c = candidates of the family.
    pub(crate) fn running_selected(&self) -> Option<&Arc<FunctionDef>> {
        let selected = self.skip_fp.filter(|_| self.next == 0)?;
        self.all
            .iter()
            .find(|c| c.body_fingerprint() == selected)
    }

    /// Every candidate of the family, those the chain has passed included.
    // Cost: O(1).
    pub(crate) fn family(&self) -> &[Arc<FunctionDef>] {
        &self.all
    }

    /// Whether the candidate at absolute index `idx` stands before the one the
    /// call selected, so that the call has already refused it.
    // Cost: O(c), c = candidates from `idx` on.
    pub(crate) fn precedes_selected(&self, idx: usize) -> bool {
        self.skip_fp.is_some()
            && self.next <= idx
            && self.all[idx..]
                .iter()
                .any(|c| Some(c.body_fingerprint()) == self.skip_fp)
    }

    /// The same chain, resumed after the candidate at absolute index `idx`.
    pub(crate) fn advanced_past(&self, idx: usize) -> Self {
        Self {
            all: Arc::clone(&self.all),
            next: idx.saturating_add(1).min(self.all.len()),
            skip_fp: self.skip_fp,
            selected_by: self.selected_by.clone(),
        }
    }

    /// Keep `args`, the arguments of the call that started the chain, unless a
    /// replacement was noted before.
    // Cost: O(a), a = arguments; O(1) once noted.
    pub(crate) fn note_replaced_args(&mut self, args: &[crate::value::Value]) {
        self.selected_by
            .get_or_insert_with(|| Arc::new(args.to_vec()));
    }

    /// The arguments [`Self::note_replaced_args`] kept.
    // Cost: O(1).
    pub(crate) fn selected_by(&self) -> Option<Arc<Vec<crate::value::Value>>> {
        self.selected_by.clone()
    }

    /// Drop every remaining candidate (`lastcall`).
    pub(crate) fn clear(&mut self) {
        self.next = self.all.len();
    }
}

/// One entry of `multi_dispatch_stack`: (function_name, remaining_candidates,
/// original_args, first_candidate_rw_params, dispatch_token). See the field doc
/// on `Interpreter::multi_dispatch_stack`. The trailing `u64` is the ADR-0019
/// E9b-0 push-order token — see `MethodDispatchFrame::dispatch_token`.
pub(crate) type MultiDispatchEntry = (
    String,
    MultiRemaining,
    Vec<Value>,
    Vec<(usize, String)>,
    u64,
);

/// One entry of `MethodDispatchFrame::remaining` (ADR-0019 E9b-1/E9b-2). A
/// `Candidate` is invoked directly as a resolved method; `Wrapper` lets a
/// method's own `.wrap()` chain fold into the same `remaining` list as prefix
/// entries instead of a separate `WrapDispatchFrame` — both variants are
/// built and consumed as of E9b-2 (`class_dispatch.rs`,
/// `vm_call_method_compiled.rs`'s wrap entry sites; the lazy mid-MRO splice
/// and advance legs in `builtins_dispatch_next.rs`).
#[derive(Debug, Clone)]
pub(crate) enum DeferralEntry {
    /// A wrapper code object; invoked with `[invocant, args...]` and shifted
    /// arg sources, mirroring today's `WrapDispatchFrame` wrapper leg.
    Wrapper(Value),
    /// A user method candidate; invoked directly as a resolved method (the
    /// existing method-frame advance leg, unchanged in substance).
    Candidate {
        owner: crate::symbol::Symbol,
        // Boxed: MethodDef is ~300 bytes, which would otherwise make every
        // DeferralEntry (including the small Wrapper(Value) variant) pay that
        // size (clippy::large_enum_variant).
        def: std::sync::Arc<MethodDef>,
        /// Whether this entry's own method-level wrap chain (if any) has
        /// already been spliced into `remaining` as `Wrapper` prefix entries
        /// — `true` for the winner's own entry (built at frame-construction
        /// time by the two wrap entry sites) and for a mid-MRO candidate
        /// after the lazy splice (`dispatch_next_candidate`); `false` for
        /// every other MRO-tail candidate, whose wrap chain (if any) is only
        /// checked when advancement actually reaches it.
        wraps_spliced: bool,
        /// Whether this `multi` joined the frame without a match against the
        /// call's arguments (`method_defer_parent_multis.rs`).
        unmatched: bool,
    },
    /// An auto-generated attribute accessor. It has no `MethodDef`, but a
    /// wrapped accessor is still a real callsame candidate after its wrapper
    /// chain has run (for example Attribute::Lazy's `compose` hook).
    Accessor {
        owner: crate::symbol::Symbol,
        name: String,
        /// The chain was entered from a context that wants the attribute's
        /// *container* (an lvalue assignment through a wrapped accessor,
        /// `A.foo = 7`), so the terminal hands back the promoted attribute
        /// cell (`rw_accessor_container`) instead of a value copy.
        want_container: bool,
    },
    /// The terminal entry of a multi DISPATCHER wrap chain (a `.wrap` on the
    /// proto `.^method_table<m>` returns). Candidate selection has not
    /// happened yet: advancing here re-dispatches `name` on the frame's
    /// CURRENT invocant and args (a wrapper's `callwith($other, |c)` may have
    /// replaced both), skipping only the dispatcher chain itself.
    Redispatch { name: String },
    /// The candidates of an ancestor whose `proto method` has a body of its
    /// own, not the proto the running method was reached through: advancing
    /// here runs that body, and its `{*}` picks among them.
    Proto {
        class: crate::symbol::Symbol,
        name: String,
        candidates: Vec<DeferralEntry>,
    },
    /// The method `name` of the newest role older than `after` on a value
    /// several roles are mixed into (`((5 but A) but B).m` out of `B.m`).
    /// Advancing here walks those roles on the frame's current invocant.
    MixinRole { name: String, after: String },
    /// The builtin method of a core-type receiver (a native value, not an
    /// `Instance`) behind a method the user `augment`ed onto that type
    /// (ADR-11276 slice 4): the last candidate of the receiver's own MRO,
    /// which is a row and not a `MethodDef`. Advancing here runs the builtin
    /// on the frame's current invocant with the augmentation hidden.
    Native { name: String, base: NativeBase },
}

/// Which native behavior a [`DeferralEntry::Native`] runs when advancement
/// reaches it. Decided once, by the frame builder, from the receiver and the
/// method name (ADR-11276 slice 4); the entry used to probe every bridge in
/// turn at advance time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum NativeBase {
    /// A grammar's own `parse` / `subparse` / `parsefile`: the `Grammar` row.
    GrammarParse,
    /// A user `new` / `BUILDALL` / `POPULATE` / `clone`: the `Mu` row.
    MuBase,
    /// A user method on a subclass of a builtin metamodel HOW.
    Metamodel,
    /// A grammar's own `ws` / `alpha` / ...: the built-in rule on the cursor.
    GrammarRule,
    /// A grammar method that overrides an inherited rule: the rule, of the
    /// grammar or role named here.
    InheritedRule(crate::symbol::Symbol),
    /// A rule that overrides an inherited method: the method, of the grammar
    /// or role named here.
    InheritedMethod(crate::symbol::Symbol),
    /// A container-protocol override on a subclass of `Array` / `Hash` /
    /// a baggy: the native behavior on the backing storage, else `Value`.
    Storage,
    /// A user method on a subclass of a built-in type whose MRO has a built-in
    /// method of that name: the built-in, run on the receiver with the
    /// override hidden.
    BuiltinAncestor,
    /// Decided by the frame's invocant value: an instance's default rendering,
    /// a mixin's inner value, or a core-type receiver's builtin.
    Value,
}

/// One entry of `Interpreter::samewith_context_stack` (ADR-0019 E9c-1).
/// Replaces the former dual-stack shape (`samewith_context_stack:
/// Vec<(String, Option<Value>)>` alongside a separately pushed/popped
/// `samewith_call_args_stack: Vec<Vec<Value>>`), which relied on every push
/// site pushing both stacks in lockstep by CONVENTION — several raw push
/// sites pushed only the context, leaving `samewith_call_args_stack.last()`
/// free to pair with the wrong (stale, deeper) context entry. Folding `args`
/// into the same struct as `name`/`invocant` makes that desync structurally
/// impossible: a site with no original-args carrier to attach passes `args:
/// None` for its own entry instead of silently leaving a separate stack
/// short by one.
#[derive(Debug, Clone)]
pub(crate) struct SamewithContext {
    /// The enclosing multi sub / method / proto's dispatch name.
    pub(crate) name: std::borrow::Cow<'static, str>,
    /// The invocant for a method dispatch; `None` for a plain sub.
    pub(crate) invocant: Option<Value>,
    /// The declaring class when the active routine is a proto method body.
    pub(crate) proto_method_owner: Option<crate::symbol::Symbol>,
    /// A directly-invoked anonymous routine. Unlike a named multi sub or
    /// method, it has no registry name to restart through, so `samewith`
    /// re-invokes this callable value.
    pub(crate) callable: Option<Value>,
    /// The original call args, when this push site has them to carry
    /// (`push_method_samewith_context`); `None` otherwise — e.g. a plain sub
    /// samewith context, or a captured `gather`-body re-push, never carried
    /// args here even before this consolidation.
    pub(crate) args: Option<std::sync::Arc<[Value]>>,
}

#[derive(Debug, Clone)]
pub(crate) struct MethodDispatchFrame {
    pub(crate) receiver_class: String,
    pub(crate) invocant: Value,
    pub(crate) args: Vec<Value>,
    pub(crate) remaining: Vec<DeferralEntry>,
    /// The FIRST (winning) candidate's scalar `is rw`/`is raw` positional params
    /// as (positional_arg_index, sigil-less_param_name). Stays fixed across the
    /// MRO chain so a `nextsame`+rw redispatch can forward the rw param's current
    /// value and route the next candidate's writeback through it (§D capstone).
    pub(crate) rw_params: Vec<(usize, String)>,
    /// ADR-0019 E9b-0: monotonic push-order token shared with `WrapDispatchFrame`/
    /// `MultiDispatchEntry`. callsame/nextsame/lastcall/nextcallee compare tokens
    /// across all three deferral stacks and pick the highest (innermost) live frame.
    pub(crate) dispatch_token: u64,
    /// ADR-0019 E9b-1/E9b-2: call-site source variable names for a wrapped
    /// method's arguments, mirroring `WrapDispatchFrame::arg_sources`.
    /// `Some` only when this frame was built at a method-wrap entry site
    /// (`class_dispatch.rs`, `vm_call_method_compiled.rs`); every other
    /// builder sets `None`. Restored (and shifted for a `Wrapper` leg's
    /// `[invocant, ...args]` call shape) so an `is rw`/sigilless parameter
    /// anywhere in the wrap chain — including the wrapped original method
    /// itself — still binds to the TRUE call-site variable
    /// (`t/wrap-invocant-arg-source.t`).
    pub(crate) arg_sources: Option<Vec<Option<String>>>,
    /// ADR-0019 E9b-2: whether the code CURRENTLY executing under this frame
    /// (the thing whose `callsame`/`callwith` call is about to run through
    /// `dispatch_next_candidate`) is a `.wrap()` wrapper BLOCK rather than a
    /// real method body. A wrapper's own positional signature is
    /// `(invocant, ...args)` (its first param is bound to SELF), so
    /// `callwith`/`nextwith`'s override args, when called from inside a
    /// wrapper, include the invocant as element 0 — the same convention the
    /// pre-E9b-2 `WrapDispatchFrame.args` used unconditionally. A real
    /// method's signature never includes the invocant positionally, so
    /// override args from a method body are invocant-EXCLUSIVE. Only
    /// `push_wrapped_method_dispatch_frame` starts this `true` (the caller
    /// always invokes the outermost wrapper directly); every other builder
    /// leaves it `false` since none of them ever enter wrapper code. Updated
    /// by `dispatch_next_candidate` immediately before each advance so a
    /// NESTED `callwith` call reads the context it is actually running in.
    pub(crate) in_wrapper: bool,
    /// The frame of a mixed-in role method whose base object has no
    /// `MethodDef` candidate behind it (#18363): it only stops a deferral in
    /// that method from reaching an enclosing method's frame. Exhausted, a
    /// deferral falls through to the no-frame native bases (the metamodel,
    /// `Mu.new`) as it would with no frame at all, never to an outer frame.
    pub(crate) exhausted_falls_through: bool,
}

/// Frame for navigating through a SUB wrapper chain during callsame/callwith.
///
/// ADR-0019 E9b-2: method wraps no longer use this frame — they fold into
/// `MethodDispatchFrame::remaining` as `DeferralEntry::Wrapper` prefix
/// entries instead, so `sub_id` is now always a real (non-zero) sub id. The
/// push helper (`Interpreter::push_wrap_dispatch_frame`) asserts this.
#[derive(Debug, Clone)]
pub(crate) struct WrapDispatchFrame {
    /// The sub id being wrapped (to prevent re-entrant wrap dispatch).
    /// Always non-zero as of E9b-2 (see the struct doc comment).
    pub(crate) sub_id: u64,
    /// Remaining callables: inner wrappers then original sub. Next to call is first.
    pub(crate) remaining: Vec<Value>,
    /// Original call arguments.
    pub(crate) args: Vec<Value>,
    /// Call-site source variable names for the wrapped sub's arguments.
    /// The outermost wrapper consumes the pending arg sources when
    /// its own signature binds, so `callsame` reaching the original would
    /// otherwise see none and reject an `is rw` parameter.
    pub(crate) arg_sources: Option<Vec<Option<String>>>,
    /// ADR-0019 E9b-0: see `MethodDispatchFrame::dispatch_token`.
    pub(crate) dispatch_token: u64,
}

impl crate::value::signature::SubsetBases for crate::runtime::Interpreter {
    // Cost: O(1) expected, one registry hash probe.
    fn subset_base(&self, name: &str) -> Option<String> {
        self.types.registry().subsets.get(name).map(|s| s.base.clone())
    }

    // Cost: O(|name|) for the key, then O(1) env and registry probes.
    fn enum_param(&self, name: &str) -> Option<Value> {
        self.enum_param_value(name)
            .filter(|_| !self.has_type_direct(name))
    }

    // Cost: O(1) expected, one cache hash probe.
    fn parameterized_type(&self, constraint: &str) -> Option<Value> {
        self.caches.cached_meta_parameterized_type(constraint)
    }

    // Cost: O(1) expected, two env probes.
    fn type_term(&self, name: &str) -> Option<Value> {
        self.scoped_type_object(name)
    }

    // Cost: O(r), r = roles in a mixin type; dispatches the existing `.^name`.
    fn type_object_name(&mut self, value: &Value) -> Option<String> {
        self.call_method_with_values(value.clone(), "^name", Vec::new())
            .ok()
            .map(|name| name.to_string_value())
    }

    // Cost: O(a) plus the parameterization method, a = type arguments.
    fn resolve_parameterized_type(&mut self, constraint: &str) -> Option<Value> {
        self.meta_parameterized_type(constraint)
    }
}

/// The winner a method-wrap entry site hands to
/// `Interpreter::enter_method_wrap_chain`: the resolver's shared `Arc` when
/// the site has one, so the wrap-prefixed deferral frame holds that same def
/// (no deep clone, and its memoized `frame_plan` stays warm, ADR-12875 D2),
/// else a borrow that is cloned only when a chain is actually entered.
#[derive(Clone, Copy)]
pub(crate) enum MethodDefRef<'a> {
    Shared(&'a std::sync::Arc<MethodDef>),
    Borrowed(&'a MethodDef),
}

impl MethodDef {
    /// The role whose body the method is written in, when it was composed from
    /// one, without the arguments of the application.
    // Cost: O(n), n = bytes of the role's name.
    pub(crate) fn declaring_role(&self) -> Option<&str> {
        let role = self.original_role.as_deref().or(self.role_origin.as_deref())?;
        Some(role.split_once('[').map_or(role, |(base, _)| base))
    }
}

impl MethodDefRef<'_> {
    /// The def as an `Arc` for a deferral entry.
    // Cost: O(1) for `Shared`; a `MethodDef` clone for `Borrowed`.
    pub(crate) fn to_arc(self) -> std::sync::Arc<MethodDef> {
        match self {
            MethodDefRef::Shared(def) => std::sync::Arc::clone(def),
            MethodDefRef::Borrowed(def) => std::sync::Arc::new(def.clone()),
        }
    }
}

impl std::ops::Deref for MethodDefRef<'_> {
    type Target = MethodDef;
    // Cost: O(1).
    fn deref(&self) -> &MethodDef {
        match self {
            MethodDefRef::Shared(def) => def,
            MethodDefRef::Borrowed(def) => def,
        }
    }
}
