use std::collections::{HashMap, HashSet};
use std::fmt;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, OnceLock};

use crate::env_capture_view::CaptureView;
use crate::symbol::Symbol;
use crate::value::Value;
use crate::value::ValueMap;

pub(crate) use crate::env_dyn_base::DynBase;
/// The lexical environment's backing map. Keyed by interned `Symbol` (an 8-byte
/// `(u32, u32)`-free `u32` handle), looked up on every variable read/write — the
/// single hottest map in the interpreter. `FxHashMap` (a non-cryptographic hash
/// over the small integer key) replaces the default `SipHash`, whose per-lookup
/// cost dominated method/variable-heavy benchmarks (perf: ~7% of self time in
/// `SipHasher::write`/`hash_one`). Iteration order is unspecified either way, so
/// no env-iteration consumer (`iter`/`keys`/`values`/pseudo-stash) is affected.
///
/// An env *tier* is this map plus the indexes derived from its key set; see
/// [`crate::env_tier::Tier`], which owns the map and is what `Env::inner`
/// actually holds.
pub(crate) use crate::env_tier::{CaptureWalk, SymMap, Tier};

mod activation_capture;
mod eval_unit_capture;
mod frame_scope;
mod outer_scope;
mod rebind;
mod record_lookup;
mod routine_owned;
pub(crate) use routine_owned::SavedMatchVar;
mod seeded_overlay;
pub(crate) mod static_link;
use static_link::same_variable;
pub(crate) use static_link::{
    OuterScope, lexically_scoped_name, with_static_links_honoured, with_static_links_suppressed,
};
pub(crate) mod stats;

/// Process-wide immutable "base" tier of the environment.
///
/// Holds the built-in enum constants (`Order`, `Endian`, `ProtocolFamily`,
/// `Signal` and their bare/qualified variant names) -- ~70 entries that are
/// constant for the whole process. They are looked up by name but never
/// mutated, removed, or iterated-over as part of the lexical environment.
///
/// Keeping them out of every per-frame `Env` overlay is the point: each
/// compiled call clones the env and the first write `Arc::make_mut`-deep-copies
/// it, an O(env_size) cost. With ~70 of the ~119 entries hoisted into this
/// shared, never-copied base, the per-call deep copy shrinks to the handful of
/// real lexicals. See docs/vm-dual-store.md (Slice 4b).
static GLOBAL_BASE: OnceLock<DynBase> = OnceLock::new();

/// Install the immutable base tier. Idempotent: the first caller wins and
/// later calls are ignored (the base is identical for every interpreter in a
/// process, so re-installation is a no-op rather than an error).
pub(crate) fn set_global_base(map: HashMap<Symbol, Value>) {
    // The base tier is read through by `get_sym` when the overlay chain misses,
    // so it is the one place a `&return` binding could become visible without
    // passing `insert_sym`. It only ever holds built-in enum values, but latch
    // the flag from here too so the invariant does not depend on that.
    if map.contains_key(&crate::symbol::wk::rebound_return()) {
        RETURN_REBOUND_SEEN.store(true, Ordering::Relaxed);
        crate::spec_gate::note_change();
    }
    // A base-tier key is answerable by `get_sym`, so it has to be latched like
    // any overlay key or the early-out would prove it absent.
    for key in map.keys() {
        crate::symbol::mark_env_key(*key);
        // ADR-19638: whatever the base holds counts as a foreign binding;
        // its constants are never a type name's own declaration.
        crate::symbol::note_foreign_binding(*key);
    }
    let _ = GLOBAL_BASE.set(DynBase::from(map.into_iter().collect::<SymMap>()));
}

/// Smallest tier whose system names a closure capture shares through a layer
/// instead of copying ([`Env::layered_capture`]). A narrower tier is a call
/// frame's own handful of names, which is cheaper to copy than to memoize and
/// which the closure then owns outright.
const CAPTURE_LAYER_MIN_KEYS: usize = 32;

#[inline(always)]
fn global_base() -> Option<&'static DynBase> {
    GLOBAL_BASE.get()
}

/// True once [`set_global_base`] has run. The per-interpreter base tier copies
/// `GLOBAL_BASE` in (see [`Env::set_dyn_base`]), so its installer checks this
/// rather than silently building a tier that is missing the built-in enums.
pub(crate) fn global_base_installed() -> bool {
    GLOBAL_BASE.get().is_some()
}

/// True if `name` is a built-in global-base constant — the process-wide enum
/// values such as `Endian` (`NativeEndian`/`LittleEndian`/`BigEndian`), `Order`
/// (`Less`/`Same`/`More`), `ProtocolFamily`, `Signal`, .... Used to recognise a
/// bare enum-value parameter (`sub f(LittleEndian)`) as a valid value-param
/// rather than an undeclared type name. Checks only the immutable base tier, so
/// a user lexical of the same name cannot mask the answer.
pub(crate) fn global_base_contains(name: &str) -> bool {
    global_base().is_some_and(|b| b.contains_key(&Symbol::intern(name)))
}

/// Env-key prefix under which a block-scoped `sub` stores its `Sub` value so a
/// closure that escapes the block can still call it by bare name (block exit
/// restores the routine registry, dropping the registration). Reserved rather
/// than the plain `&name` key: while the block is live the registry entry is
/// authoritative — it carries `state` variables and the wrap chain — and the
/// bareword/call paths consult `&name` *ahead* of it. Read only after the
/// registry misses. See `exec_register_sub_op`.
pub(crate) const BLOCK_LEXICAL_SUB_PREFIX: &str = "__mutsu_block_lexical_sub::";

/// Env-key prefix under which a class body's `my method` stores its `Sub`
/// value. Unlike a block `sub` (whose registry entry stays authoritative while
/// the block is live), the methods of the class are closures over the body and
/// the lexical method shadows a same-named routine registered globally: `&STORE`
/// in a sibling method is the class's own `my method STORE`.
pub(crate) const CLASS_LEXICAL_METHOD_PREFIX: &str = "__mutsu_class_lexical_method::";

/// The env key / local-slot name of a **user lexical** spelled `$self`.
///
/// `self` is a *term* in Raku, not a `$`-sigiled variable, and mutsu binds a
/// method's invocant to the sigil-less env key `"self"`. Scalars are otherwise
/// stored sigil-less too, so a user's `my $self` would land on that very key and
/// be silently replaced by whatever invocant the enclosing closure is next
/// called with (ADR-0061). The sigiled spelling is reserved for the user
/// lexical: no ordinary scalar carries its `$`, so `"$self"` cannot collide.
///
/// Only the *lexical* takes this key. `"self"` still means the invocant
/// everywhere, and a routine whose own signature declares a `$self` parameter
/// (`method m($self: $n)`, `sub ($self)`, `-> $self, $x`) binds that parameter
/// under this key — see `ParamDef::storage_name`.
pub(crate) const LEX_SELF: &str = "$self";

/// Internal assignment target emitted for `self = ...` inside a method.
///
/// A method's implicit invocant is normally immutable, but an aggregate
/// invocant such as `@items` is a caller-owned container and Raku lets a
/// method replace that container through `self`.  Keeping this marker out of
/// the user namespace lets the ordinary assignment machinery perform the
/// write-through without making plain object/scalar invocants mutable.
pub(crate) const IMPLICIT_SELF_ASSIGN_NAME: &str = "__mutsu_implicit_self_assign";

/// Render a scalar variable's env/AST name with its `$` sigil, without doubling
/// the sigil [`LEX_SELF`] already carries.
pub(crate) fn sigiled_scalar_name(name: &str) -> String {
    if name == LEX_SELF {
        name.to_string()
    } else {
        format!("${}", name)
    }
}

/// True if `name` is a *plain user lexical* env key — a `my`/`our`-declared
/// scalar/array/hash/sub whose name is an ordinary lowercase identifier (stored
/// scalar-sigilless, e.g. `$x` → `"x"`, `@a` → `"@a"`). These are the only env
/// keys a closure body reaches exclusively through a `GetGlobal`-family opcode,
/// so the compiler's `free_var_syms` set already lists every one a closure can
/// reference. The closure-capture upvalue path
/// ([`crate::runtime::Interpreter::capture_closure_env`], single-store Slice E)
/// uses this to drop the *non-free* plain lexicals from a closure's captured env
/// while keeping everything else.
///
/// Everything that is NOT a plain user lexical is kept by the capture, because a
/// closure body may read it through a dedicated opcode the free-var scan cannot
/// see: `self` (attribute access), special vars (`$_`→`"_"`, `$/`→`"/"`,
/// `$!`→`"!"`, `$?FILE`→`"?FILE"`, …), dynamic vars (`$*x`→`"*x"`/`"$*x"`), match
/// captures (`$0`→`"0"`, `$<n>`→`"<n>"`), `&?ROUTINE`/`&?BLOCK`, the `__mutsu_*`
/// shadow-meta, and type names (uppercase-initial). The classification is
/// therefore deliberately conservative: it returns `true` (droppable) only for a
/// lowercase-identifier-shaped name (optionally `@`/`%`/`&`-sigiled), and `self`
/// — the one lowercase system name read via a dedicated opcode — is excluded.
#[inline]
pub(crate) fn is_plain_user_lexical(name: &str) -> bool {
    if name == "self" {
        return false;
    }
    let b = name.as_bytes();
    let Some(&first) = b.first() else {
        return false;
    };
    // The character that decides the name's "kind": for a sigiled array/hash/sub
    // key it is the char after the sigil; otherwise the first char (scalars are
    // stored sigil-less). A plain user lexical starts there with a lowercase
    // ASCII letter. Anything else — uppercase (types), `?`/`*`/`/`/`!`/`<`
    // (specials/dynamics/captures), a digit (positional captures), `_` (`$_`,
    // `@_`), or `__mutsu_*` — is a system name the capture must keep.
    //
    // `$` is in the sigil set for the one key that carries it: [`LEX_SELF`], the
    // reserved key of a user `my $self` (ADR-0061). It IS a plain user lexical
    // and must be droppable when it is not free — kept unconditionally, a stale
    // outer `$self` would shadow the routine-local one a nested closure captures.
    // A dynamic key like `"$*x"` still has decider `*`, so it stays kept.
    // A term key (`\x`, a sigilless binding or constant, ADR-12441) is
    // decided like a sigiled key, by the character after its prefix.
    let decider = if matches!(first, b'@' | b'%' | b'&' | b'$' | b'\\') {
        b.get(1).copied()
    } else {
        Some(first)
    };
    match decider {
        Some(c) if c.is_ascii_lowercase() => true,
        // An uppercase initial marks a type name only where a type name can
        // stand: a sigil-less key (scalars are stored sigil-less, so `X` may be
        // either). Behind an `@`/`%` sigil it is an ordinary user array or hash
        // (`our @A000793`, `my %Cache`): no type, special or dynamic is
        // spelled that way (dynamics carry their `*` twigil). Classed as
        // system names, the arrays a module exported were kept in every
        // closure capture and walked by every `.map` plan, so a program that
        // imported a few hundred of them ran its closures several times slower
        // (#19324). A qualified `@Pkg::X` stays a system name: it is a package
        // variable, which a closure and a `start` worker must carry whether or
        // not they name it (`@GLOBAL::x` assigned in a sub, read in a worker).
        Some(c) if c.is_ascii_uppercase() && matches!(first, b'@' | b'%') => {
            !crate::qualified::has_separator(&name[1..])
        }
        _ => false,
    }
}

/// User lexical names that a selected EVAL context may carry. An uppercase
/// initial can name a scalar, array, hash or code lexical as well as a type;
/// all of them belong to the selected static scope. Qualified names are
/// package bindings and retain their ordinary package resolution.
#[inline]
pub(crate) fn is_eval_context_lexical(name: &str) -> bool {
    if crate::qualified::is_qualified_str(name) {
        return false;
    }
    if is_plain_user_lexical(name) {
        return true;
    }
    name.trim_start_matches(['$', '@', '%', '&', '\\'])
        .chars()
        .next()
        .is_some_and(char::is_uppercase)
}

/// [`is_plain_user_lexical`], also accepting an uppercase-initial term key
/// (`\U`, a sigilless binding or constant): the term namespace holds no type
/// names, so the case check that keeps a type `U` apart from a scalar `$U` has
/// nothing to separate there.
#[inline]
pub(crate) fn is_user_lexical_or_term_key(name: &str) -> bool {
    is_plain_user_lexical(name)
        || (name.starts_with(crate::term_names::TERM_PREFIX) && is_user_variable_key(name))
}

/// True if `name` has the shape of a user variable's env key -- an identifier
/// of either case (`$F` -> `"F"`, `@Items` -> `"@Items"`), not `self`, a
/// special/dynamic/capture key or `__mutsu_*` metadata.
///
/// Unlike [`is_plain_user_lexical`] this accepts an uppercase-initial name, so
/// it cannot by itself tell a scalar `$F` from a type `F` (both are key `"F"`).
/// Use it only where the caller has already established the key is a variable
/// -- e.g. it names a `my` declaration that owns a local slot (#9459) -- and
/// the case check would only reject legitimate `my $F` variables.
#[inline]
pub(crate) fn is_user_variable_key(name: &str) -> bool {
    if name == "self" {
        return false;
    }
    let b = name.as_bytes();
    let decider = match b.first() {
        Some(b'@' | b'%' | b'&' | b'$' | b'\\') => b.get(1).copied(),
        other => other.copied(),
    };
    matches!(decider, Some(c) if c.is_ascii_alphabetic())
}

/// True for an *attribute-twigil* env key (`!x`, `@!x`, `%.x`, `$.y`, …): a
/// per-frame materialization of one of `self`'s attributes rather than a
/// lexical.
///
/// The closure capture must never snapshot one: the closure has to read the
/// attribute through its captured `self` at RUN time, because a creation-time
/// copy goes stale the moment the instance mutates (a `start` block reading
/// `@!before` inside `Cro::CompositeConnector.connect` saw an empty
/// pre-mutation copy).
#[inline]
pub(crate) fn is_attr_twigil_env_key(name: &str) -> bool {
    let bare = match name.as_bytes().first() {
        Some(b'@' | b'%' | b'&' | b'$') => &name[1..],
        _ => name,
    };
    let b = bare.as_bytes();
    matches!(b.first(), Some(b'!') | Some(b'.')) && b.len() > 1 && b[1].is_ascii_alphabetic()
}

/// True when `name` is a sigil-less env key that holds a *magic variable* rather
/// than a name binding, and must therefore never be read as a lexical
/// type/package alias.
///
/// A lexically scoped `my class Foo` binds `env["Foo"]` to a `Package` naming its
/// mangled storage symbol, and several bare-name type lookups resolve a short
/// name through exactly that binding (see
/// [`crate::runtime::Interpreter::resolve_bare_type_name`]). The topic `$_` is
/// stored sigil-less as `"_"`, which collides with the identifier `_` in that
/// namespace: entering a routine seeds the implicit topic with the `Any` type
/// object, so `env.get("_")` answers `Package(Any)` and those lookups read the
/// topic as if it were a `my class _` aliasing `Any`. Inside a routine that
/// turned an unresolvable `_(1, 2)` into a coercion to `Any` returning `(1, 2)`
/// instead of "Unknown function: _" — which is how `EVAL '10_.0'` (parsed as a
/// speculative `infix:<_>`) stopped throwing whenever the `EVAL` ran inside a
/// routine.
///
/// `_` is the only sigil-less magic key that is also a legal bare identifier
/// (`/`, `!`, `?FILE`, `0`, `<n>`, `*x`, `__mutsu_*` are all unreachable as type
/// names), so this is deliberately exactly one name.
///
// TODO: the real fix is to stop storing the topic under a key that lives in the
// identifier namespace (`"$_"`, or a reserved prefix like `LEX_SELF`), which
// would also make a genuine `class _ { }` reachable — it is unreachable through
// these lookups for as long as the collision stands.
#[inline]
pub(crate) fn is_magic_sigilless_key(name: &str) -> bool {
    name == "_"
}

/// True for a dynamic variable's env key (the `*` twigil): `$*x` → `"*x"` (scalars
/// are stored sigil-less), `@*x` → `"@*x"`, `%*VAR` → `"%*VAR"`, `&*f` → `"&*f"`.
///
/// A dynamic variable is resolved through the *caller* chain at call time, never
/// from a lexical capture. Closure machinery that carries a captured value across
/// calls must therefore skip these names: persisting one pins the closure to the
/// value seen on its first call, so a later
/// re-assignment by the caller becomes invisible (`our %*VAR = ...` re-set per row
/// of a truth table left every row reading row 1's bindings — roast
/// integration/99problems-41-to-50.t P46).
#[inline]
pub(crate) fn is_dynamic_var_name(name: &str) -> bool {
    let b = name.as_bytes();
    let Some(&first) = b.first() else {
        return false;
    };
    let decider = if matches!(first, b'@' | b'%' | b'&') {
        b.get(1).copied()
    } else {
        Some(first)
    };
    decider == Some(b'*')
}

/// Whether `key` — an *env key*, not a source-level variable name — names a
/// dynamic variable: `*x`, `$*OUT`, `@*ARGS`, `%*ENV`, `&*foo`.
///
/// Deliberately distinct from [`is_dynamic_var_name`], which strips at most one
/// `@`/`%`/`&` and so answers `false` for a key that kept its `$` sigil. Env
/// keys are *mostly* stored sigil-less for scalars, but not always — the
/// built-in dynamics are seeded under their full spelling (`$*OUT`,
/// `$*ERR`, …; see `Interpreter::init_io_environment_impl`), and the
/// closure-capture merge must recognize exactly those. This predicate is the
/// one that merge has always used, lifted out of it verbatim so the memoized
/// [`crate::symbol::flags::DYNAMIC_VAR_ENV_KEY`] bit cannot drift from it.
#[inline]
pub(crate) fn is_dynamic_var_env_key(key: &str) -> bool {
    key.trim_start_matches(['$', '@', '%', '&'])
        .starts_with('*')
}

/// Monotonic, process-global flag: set the first time any closure-writeback
/// metadata key is inserted into *any* env. These keys --
/// `__mutsu_sigilless_readonly::*`, `__mutsu_sigilless_alias::*`,
/// `__mutsu_state_key::*`, `__mutsu_predictive_seq_iter::*` -- drive the
/// per-call sigilless/alias/state-var write-back scans in the closure exit path
/// (`call_compiled_closure`). The common program never creates any of them, so
/// the closure path consults [`closure_meta_keys_possible`] to skip those
/// scans (and their `format!` allocations) entirely.
///
/// Soundness: every such key is created via the String-keyed [`Env::insert`]
/// (always a `format!` result), so detecting them there catches *every*
/// creation site regardless of which of the ~20 scattered callers inserts it --
/// the robustness the per-site approach could not guarantee. The flag is
/// monotonic and global: once `true` it stays `true`, and `true` only ever
/// makes the (correct) scan run, so an over-set is conservative, never wrong.
/// A program's metadata lives in its own (per-thread) env, and the creating
/// `insert` runs earlier in that thread's program order than any closure that
/// reads it, so `Relaxed` ordering suffices.
static CLOSURE_META_KEY_SEEN: AtomicBool = AtomicBool::new(false);

/// The `__mutsu_sigilless_*` half of [`CLOSURE_META_KEY_SEEN`], on its own.
///
/// A sigilless/`:=` binding is a *per-slot* fact: the store path's forward
/// alias-chain walk starts at one slot's `__mutsu_sigilless_alias::` key and the
/// readonly refusal reads one slot's `__mutsu_sigilless_readonly::` key. The
/// scalar-store fast path therefore wants to ask "does THIS slot have one",
/// which needs the whole-program latch only as the cheap `false` answer for a
/// program that never made such a binding. Lumped in with the `state` and
/// predictive-`Seq` families it could not do that. Same soundness argument as
/// [`CLOSURE_META_KEY_SEEN`], of which this is a strict subset.
static SIGILLESS_META_KEY_SEEN: AtomicBool = AtomicBool::new(false);

/// Monotonic, process-global flag for `__mutsu_sigilless_readonly::*` keys
/// alone.
///
/// [`CLOSURE_META_KEY_SEEN`] lumps four unrelated key families together, so a
/// program that creates a `__mutsu_state_key::` (a `state` variable) or a
/// `__mutsu_predictive_seq_iter::` arms the readonly probe too -- and that
/// probe runs on EVERY whole-variable assignment (`OpCode::CheckReadOnly`),
/// building an `__mutsu_sigilless_readonly::<name>` key and hashing it
/// into the env for a key the program never created. Sigilless/`:=` readonly
/// markers are much rarer than `state` variables, so they deserve their own
/// latch. Same soundness argument as [`CLOSURE_META_KEY_SEEN`]: every creation
/// site is a String-keyed [`Env::insert`], the flag is monotonic, and an
/// over-set only makes the (correct) probe run.
static SIGILLESS_READONLY_KEY_SEEN: AtomicBool = AtomicBool::new(false);

/// Monotonic, process-global flag for `^name` placeholder-parameter keys (`$^a`
/// & co, bound under their careted name). Every by-name env *write* and *read*
/// (`set_env_with_main_alias` / `get_env_with_main_alias` — i.e. every mirrored
/// local store) otherwise probes for a de-careted alias, costing a `format!` plus
/// a `Symbol::intern`ing env lookup per store. Placeholder params are bound
/// through the String-keyed [`Env::insert`], so the same soundness argument as
/// [`CLOSURE_META_KEY_SEEN`] applies: monotonic, and an over-set only makes the
/// (correct) probe run.
static PLACEHOLDER_KEY_SEEN: AtomicBool = AtomicBool::new(false);

/// Monotonic, process-global flag for a lexically rebound `&return`
/// (`my &return = ...` / `my &return := ...`).
///
/// Raku lets `return` be rebound lexically, so *every* routine return has to ask
/// "is `&return` bound here?" before raising the built-in return signal — both
/// the interpreter's `OpCode::Return` arm and the JIT's `ret` shim. That question
/// is an `Env::get_sym` miss, which walks the whole overlay/parent chain and then
/// consults [`GLOBAL_BASE`]: measured as ~2% of `bench-fib`, where it is pure
/// waste (2 chain tiers hashed per call, 6421 `get_sym` entries for 3193 calls,
/// all of them misses).
///
/// Rebinding `&return` is vanishingly rare, and the binding can only become
/// visible to a return by first being *inserted* into an env — every insert path
/// funnels through [`Env::insert_sym`] (`insert` / `insert_through*` /
/// `entry_or_insert*` all delegate to it), so
/// latching the flag there catches every creation site. Same soundness argument
/// as [`CLOSURE_META_KEY_SEEN`]: the flag is monotonic, the insert runs earlier in
/// program order than any return that could observe the binding, and an over-set
/// only makes the (correct) probe run.
static RETURN_REBOUND_SEEN: AtomicBool = AtomicBool::new(false);

/// True if a `__mutsu_sigilless_readonly::*` key may exist in some env. See
/// [`SIGILLESS_READONLY_KEY_SEEN`]. Strictly narrower than
/// [`closure_meta_keys_possible`], so it is the right gate for a probe that
/// only looks for that one key family.
#[inline]
pub(crate) fn sigilless_readonly_keys_possible() -> bool {
    SIGILLESS_READONLY_KEY_SEEN.load(Ordering::Relaxed)
}

/// True if any closure-writeback metadata key may exist in some env. See
/// [`CLOSURE_META_KEY_SEEN`].
#[inline]
pub(crate) fn closure_meta_keys_possible() -> bool {
    CLOSURE_META_KEY_SEEN.load(Ordering::Relaxed)
}

/// Words of [`SIGILLESS_READONLY_NAME_BITS`]: 1024 x 64 = 65536 bits.
const SIGILLESS_READONLY_NAME_WORDS: usize = 1024;

/// A bit set over the NAMES that have a `__mutsu_sigilless_readonly::<name>`
/// marker, indexed by the low 16 bits of the name's symbol id (two names may
/// share a bit; a collision only makes the correct probe run). Raised beside
/// [`SIGILLESS_READONLY_KEY_SEEN`] by [`note_env_key`], so it is exactly as
/// sound as that latch, and lock-free like it: the probe it gates runs on every
/// whole-variable assignment.
static SIGILLESS_READONLY_NAME_BITS: [AtomicU64; SIGILLESS_READONLY_NAME_WORDS] =
    [const { AtomicU64::new(0) }; SIGILLESS_READONLY_NAME_WORDS];

/// True if a `__mutsu_sigilless_readonly::<name>` marker may exist in some env
/// for `name` (the variable's own name, not the marker key). `false` proves the
/// probe for that marker would miss, so the caller skips building the key and
/// hashing it into the env. A program that bound one sigilless name (a loaded
/// module's `my \x`) no longer makes every other assignment pay for the probe.
// Cost: O(1).
#[inline]
pub(crate) fn sigilless_readonly_key_possible_for(name: Symbol) -> bool {
    if !SIGILLESS_READONLY_KEY_SEEN.load(Ordering::Relaxed) {
        return false;
    }
    let bit = name.raw_id() as usize & (SIGILLESS_READONLY_NAME_WORDS * 64 - 1);
    SIGILLESS_READONLY_NAME_BITS[bit >> 6].load(Ordering::Relaxed) & (1 << (bit & 63)) != 0
}

/// True if any `__mutsu_sigilless_*` key may exist in some env. Strictly
/// narrower than [`closure_meta_keys_possible`]. See [`SIGILLESS_META_KEY_SEEN`].
#[inline]
pub(crate) fn sigilless_meta_keys_possible() -> bool {
    SIGILLESS_META_KEY_SEEN.load(Ordering::Relaxed)
}

/// True if any `^name` placeholder-parameter key may exist in some env. See
/// [`PLACEHOLDER_KEY_SEEN`].
#[inline]
pub(crate) fn placeholder_var_possible() -> bool {
    PLACEHOLDER_KEY_SEEN.load(Ordering::Relaxed)
}

/// True if some env may hold a lexically rebound `&return`. See
/// [`RETURN_REBOUND_SEEN`].
#[inline]
pub(crate) fn return_rebound_possible() -> bool {
    RETURN_REBOUND_SEEN.load(Ordering::Relaxed)
}

/// Flip [`CLOSURE_META_KEY_SEEN`] / [`PLACEHOLDER_KEY_SEEN`] and the other latches
/// if `key` is one of the tracked metadata keys. The outer `__mutsu_` / `^` gates
/// keep this ~1 byte compare for ordinary lexical names (which never start with
/// `_` or `^`).
///
/// `pub(crate)` because the Symbol-keyed [`Env::insert_sym`] does not run it (its
/// callers write pre-interned lexical slots, never metadata keys); a caller that
/// routes a *name-derived* write through `insert_sym` must call this itself to
/// keep the latches sound.
#[inline]
pub(crate) fn note_env_key(key: &str) {
    if key.as_bytes().starts_with(b"^") {
        PLACEHOLDER_KEY_SEEN.store(true, Ordering::Relaxed);
        return;
    }
    if key.as_bytes().starts_with(b"__mutsu_") {
        if key.starts_with("__mutsu_sigilless_") {
            CLOSURE_META_KEY_SEEN.store(true, Ordering::Relaxed);
            SIGILLESS_META_KEY_SEEN.store(true, Ordering::Relaxed);
            if let Some(name) = key.strip_prefix("__mutsu_sigilless_readonly::") {
                note_sigilless_readonly_name(Symbol::intern(name));
            }
        } else if key.starts_with("__mutsu_state_key::")
            || key.starts_with("__mutsu_predictive_seq_iter::")
        {
            CLOSURE_META_KEY_SEEN.store(true, Ordering::Relaxed);
        }
    }
}

/// Raise the latches a `__mutsu_sigilless_readonly::<name>` key arms, for a
/// caller that holds the NAME's symbol: [`note_env_key`] on that key would
/// strip the prefix and intern the name again. The name's bit is set first,
/// then the general latch, so a reader that sees the latch never sees an
/// empty name set.
// Cost: O(1).
#[inline]
pub(crate) fn note_sigilless_readonly_name(name: Symbol) {
    CLOSURE_META_KEY_SEEN.store(true, Ordering::Relaxed);
    SIGILLESS_META_KEY_SEEN.store(true, Ordering::Relaxed);
    let bit = name.raw_id() as usize & (SIGILLESS_READONLY_NAME_WORDS * 64 - 1);
    SIGILLESS_READONLY_NAME_BITS[bit >> 6].fetch_or(1 << (bit & 63), Ordering::Relaxed);
    SIGILLESS_READONLY_KEY_SEEN.store(true, Ordering::Relaxed);
}

/// Copy-on-write environment wrapper.
///
/// Wraps `Arc<HashMap<Symbol, Value>>` so that cloning is O(1) (just an Arc bump).
/// Mutation goes through `Arc::make_mut`, triggering a deep clone only when
/// the Arc is shared.  Symbol keys make the deep clone cheaper: key clone is
/// O(1) (Copy) instead of O(n) heap allocation for String keys.
///
/// Name lookups (`get`/`contains_key`/`get_mut`) fall back to the shared
/// immutable [`GLOBAL_BASE`] tier on an overlay miss. Iteration, removal, and
/// in-place value iteration operate on the overlay only -- the base tier is a
/// read-only constant pool (built-in enums), not part of the mutable lexical
/// environment, so it is invisible to `iter`/`keys`/`values`/`len`/`remove`.
#[derive(Clone)]
pub struct Env {
    inner: Arc<Tier>,
    /// Optional read-through "parent" tier: the enclosing call frame's whole env
    /// (itself possibly scoped, forming a *chain*). When present (a *scoped* env),
    /// name lookups fall through overlay -> parent-chain -> [`GLOBAL_BASE`], but
    /// `insert`/`remove`/`get_mut` and iteration (`iter`/`keys`/`values`/`len`)
    /// operate on this frame's overlay only.
    ///
    /// `parent=None` is the flat env: byte-identical to the pre-scoped behavior,
    /// so every non-converted dispatch path and the ~80 env-iteration consumers
    /// are unaffected. Holding the *whole* parent `Env` (not just its overlay
    /// `HashMap`) is what makes nesting free: a method already under a scoped
    /// overlay that calls another method just chains a new child over it, instead
    /// of `flattened()`-merging the 2-tier env into a flat map per nested call
    /// (the O(env) cost measured in PR #2683 / docs/vm-dual-store.md). The chain
    /// always bottoms out at a flat (`parent=None`) env, so [`GLOBAL_BASE`] is
    /// consulted exactly once at the chain's tail.
    ///
    /// A scoped env is transient -- it is only ever the live `self.env` during a
    /// converted call frame's own opcode execution and the `saved_env` slots that
    /// restore it. Anything that captures the env into a long-lived structure
    /// (a `Sub` closure, an END phaser, a thread) flattens it first via
    /// [`Env::flattened`] / `clone_env`, so an overlay-only iteration consumer is
    /// never starved of parent-chain lexicals. See docs/vm-dual-store.md (Slice 6).
    parent: Option<Arc<Env>>,
    /// Tombstones: keys `remove`d in this scoped overlay that still exist in the
    /// `parent`/base tier. Because the overlay can only *add* shadowing entries,
    /// a plain overlay `remove` cannot hide a parent key; a tombstone records
    /// "this key is deleted in this scope" so `get`/`contains_key` stop falling
    /// through to the parent. This is what makes "clear inherited state" idioms
    /// (e.g. `my $x` clearing an outer `\x`'s `__mutsu_sigilless_readonly::x`)
    /// behave correctly under a scoped overlay. `None` for flat envs (no scope to
    /// shadow). Tombstones are dropped with the overlay on return and are never
    /// merged back (a callee-local removal must not delete the caller's key).
    // Keyed by interned `Symbol`; use `FxHashSet` (non-cryptographic hash over
    // the small integer key), not the default `SipHash`. `is_tombstoned` runs on
    // every env lookup that misses the overlay and walks the parent chain, so a
    // `SipHash` here showed up as ~5% of self time on method-heavy benchmarks
    // (mzef ctor) — the same reason `SymMap` is `FxHashMap`.
    tombstones: Option<Box<rustc_hash::FxHashSet<Symbol>>>,
    /// A closure's captured env, chained UNDER the whole parent chain rather
    /// than merged into this overlay key by key (ADR-0092).
    ///
    /// Name lookups on a frame that has one resolve
    /// `overlay -> parent chain -> GLOBAL_BASE -> fallback`. That is exactly
    /// the precedence the per-key merge in `call_compiled_closure_in_unit`
    /// used to build by hand: its default was `entry_or_insert_sym_with`
    /// (don't overwrite anything already visible from the caller, base tier
    /// included), so the caller chain and the base already won over every
    /// captured name — and the probes inserted *nothing* in the ordinary case,
    /// because the capture had been filtered out of the very chain it was then
    /// compared against
    /// ([#7565](https://github.com/tokuhirom/mutsu/issues/7565)). Removing the
    /// loop is worth ~1 000 instructions per closure call over a ~12-entry
    /// capture; the mechanism here costs most of that back on a chain with no
    /// capture, so the case for it is §2 of the ADR (a probe loop that provably
    /// does nothing should not exist) rather than the number.
    ///
    /// The merge's explicit OVERWRITE cases (a captured `ContainerRef` cell, a
    /// lexical `self`, a non-routine block's topic and `$!`, the authoritative
    /// and owned capture lists, per-instance state) still insert into the
    /// overlay, which is above both.
    ///
    /// Every reader that walks the chain must treat this as a tier below it:
    /// [`Self::get_sym`]/[`Self::contains_key_sym`] consult every fallback in
    /// the chain, not just the leaf's — which is what keeps a *callee* of the
    /// closure resolving captured names, as it did when they lived in the
    /// frame overlay it chains over,
    /// [`Self::flattened`]/[`Self::filtered_flat`]/[`Self::filtered_flat_capture`]
    /// layer it in underneath. On a call frame (a scoped env) iteration
    /// (`iter`/`keys`/`values`/`len`) is overlay-only as before and so does
    /// NOT see it — which is what the exit writeback wants, since a captured
    /// name the body never touched was never its own write. On a flat env --
    /// a layered closure capture ([`Self::layered_capture`]) -- it holds the
    /// capture's shared system-name layers, and iteration sees them
    /// ([`Self::iter_tier`]).
    fallback: Option<Arc<crate::env_capture_view::CaptureView>>,
    /// True when this env, or any tier below it, carries a
    /// [`fallback`](Self::fallback).
    ///
    /// The lookup loops need "does this chain have a fallback at all?" *before*
    /// they know the answer is a miss, and asking it by walking the chain would
    /// cost more than the fallback saves. It is a one-way latch maintained by
    /// the two mutators that can make it true ([`Self::scoped_child`] inherits
    /// the parent's, [`Self::set_capture_fallback`] sets it) and is false for
    /// every env built flat — [`Self::flattened`] and the `filtered_flat*`
    /// family fold any fallback into the map they return.
    chain_has_fallback: bool,
    /// For a closure capture built by [`Self::layered_capture`] — a flat env
    /// whose fallback holds the shared system-name layers — this env's
    /// overlay folded over that fallback, which is what iterating the capture
    /// must see ([`Self::iter`] and friends). Built on first ask; dropped by
    /// every overlay write ([`Self::cow_mut`]) and fallback install. Always
    /// empty on any other env.
    capture_merged: OnceLock<Arc<Tier>>,
    /// Non-zero on the two tiers of an import region (ADR-14140). On the
    /// *import layer* (`id << 1`) the names an import scope's imports bind
    /// live, below the block tier the region runs over, and the region drops
    /// the whole layer on exit; the id is what the import scope records. On the
    /// block tier above it (`id << 1 | 1`) the region's own writes land (see
    /// [`Env::open_import_region`]). One field for both, so `Env` stays under
    /// the 128 bytes `clippy::result_large_err` allows in a `Result`.
    import_tag: u32,
    /// Number of parent tiers below this env (0 for a flat env). Used to bound
    /// the chain length: a recursive function would otherwise grow the chain one
    /// tier per call, making `get`/`Drop`/`flattened` recurse to the recursion
    /// depth. [`Self::scoped_child`] flattens the parent once the chain reaches
    /// [`MAX_OVERLAY_DEPTH`], so the chain length (hence lookup cost and `Drop`
    /// recursion) stays O(1) while shallow nesting (methods, ~2-5 deep) pays no
    /// flatten.
    depth: u16,
    /// This env's visible `?FILE`, pre-interned — see [`Env::source_file_sym`].
    file_sym: Option<Symbol>,
    /// The running frame's identity for non-local `return` and per-callable
    /// state (`once`, flip-flops) -- see [`FrameIds`]. A field, not an entry
    /// of the name map: it is per frame, so a closure capture copies it as
    /// one value instead of carrying it as a captured name, and a callee's
    /// return merge has nothing to leak back (ADR-12529 phase 1). Every
    /// derived env inherits it: a scoped child or block tier from its parent,
    /// a flattened or captured env from the env it was built from.
    frame_ids: FrameIds,
    /// Whether this env is the root tier of a call frame: [`Self::scoped_child`]
    /// sets it, every other constructor (block tiers, flattened envs,
    /// captures) leaves it clear. A closure capture stops its walk at the
    /// running frame's root (ADR-12529 phase 3, see [`Self::layered_capture`]).
    frame_root: bool,
    /// True when this env, or any tier below it, is a frame root whose
    /// overlay carries a static link (`Tier::static_link`, ADR-12529 phase
    /// 3): the lookup loops then take the
    /// walk that follows links ([`Self::get_sym_with_fallback`]), and every
    /// other chain keeps the plain loop with no per-tier test. Inherited like
    /// [`chain_has_fallback`](Self::chain_has_fallback).
    chain_has_static_link: bool,
    /// On a frame root: the code running the frame was declared at program
    /// scope (`CompiledCode::outer_is_unit`), so a lexical that misses the
    /// frame continues at the program scope, past the caller frames
    /// (ADR-12529 phase 3, `env::static_link`). A flag rather than a stored
    /// link, so marking a frame costs no allocation; the program scope's
    /// position is found when a lookup first needs it.
    outer_is_unit: bool,
    /// On a frame root marked [`outer_is_unit`](Self::outer_is_unit): the
    /// running code was declared at the top level of a compunit other than
    /// the program's (a loaded module's routine). Its lexical outer is that
    /// compunit's file scope, whose lexicals live in the per-compunit stores,
    /// never the program scope this chain bottoms out at, so a lexical that
    /// misses the frame does not continue there (ADR-12529 phase 3,
    /// [`Self::mark_outer_is_foreign_unit`]).
    outer_is_foreign_unit: bool,
    /// On a frame root running a closure: its capture is its lexical outer
    /// (ADR-12529 phase 3, [`Self::mark_outer_is_capture`]). A lexically
    /// scoped name that misses the frame's own tiers answers from the capture,
    /// then from the program scope, before any caller frame.
    outer_is_capture: bool,
    /// On a frame root: the frame is a routine's, so it owns its `$/` (with
    /// the capture views) and `$!`. A by-name lookup of one stops here
    /// instead of continuing into the caller frames (ADR-12529 phase 3,
    /// [`Self::get_routine_owned_sym`]).
    owns_routine_state: bool,
    /// True when this env, or any tier below it, is a frame root marked by
    /// [`Self::mark_owns_routine_state`]; only such a chain takes the
    /// routine-owned walk. Inherited like
    /// [`chain_has_static_link`](Self::chain_has_static_link).
    chain_has_routine_owner: bool,
    /// The by-name writes this env's **frame tier** has taken since the frame
    /// opened, recorded only for an env whose tier was collapsed into the flat
    /// map by [`Self::flattened_for_frame`]. `None` everywhere else — a scoped
    /// env's overlay *is* that record, so there is nothing to keep beside it.
    /// See [`Self::flattened_for_frame`].
    ///
    /// `Arc` rather than a plain `Vec` so cloning an env (once per light call,
    /// on the swap path) stays a refcount bump; the log is copy-on-write like
    /// `inner`.
    frame_writes: Option<Arc<crate::frame_write_log::FrameWriteLog>>,
    /// Index of the overlay keys that are *code env entries* (`&foo` and their
    /// `__mutsu_callable_id::` markers — see [`Symbol::is_code_env_entry`]),
    /// so a block scope can save/restore them in O(routine bindings) instead of
    /// O(whole env). See [`Self::code_env_keys`].
    ///
    /// `None` means "not indexed": the answer is recomputed by one overlay scan
    /// on the next ask. Every env starts that way and stays that way unless
    /// something actually asks — which keeps the maintenance hook in
    /// [`Self::insert_sym`] down to one `is_some()` branch on the envs (nearly
    /// all of them) that never run a block-scope save.
    ///
    /// A *superset* index, never a subset: it may name a key that has since
    /// been removed (removals do not prune it), so every consumer re-reads the
    /// overlay through the key. It must never MISS a present key, which is why
    /// every whole-map rebuild (`flattened`, `filtered_flat`, `From<HashMap>`)
    /// resets it to `None` rather than carry a stale one forward.
    ///
    /// `Arc` for the same reason as `frame_writes`: an env clone stays a
    /// refcount bump.
    code_entries: Option<Arc<Vec<Symbol>>>,
    /// The **per-interpreter** never-copied base tier: the built-in dynamic
    /// variables (`$*OUT`, `$*CWD`, `%*ENV`, `@*ARGS`, `$*REPO`, ...) the
    /// interpreter seeds once at startup. ADR-0086.
    ///
    /// Read exactly like [`GLOBAL_BASE`] — at the chain's tail, after the
    /// overlay and every parent tier — but per interpreter rather than per
    /// process, because these values are not process constants: the IO handles
    /// and `$*PROGRAM`/`@*ARGS` belong to one interpreter (Test::Util's
    /// `is_run` fast path runs a nested one in the same process) and `$*CWD`
    /// is mutable. A write is *promoted* into the writer's own overlay, where
    /// it shadows the base; the base map itself is immutable for the
    /// interpreter's life, so it can be shared by `Arc` with no
    /// copy-on-write.
    ///
    /// Why they are not in the env at all: a closure capture keeps every key
    /// that is not a plain user lexical, so all ~20 of them were rebuilt —
    /// inserted, `Value`-cloned, later dropped — on *every* closure creation,
    /// and the call-time merge (`entry_or_insert_sym_with`, "don't overwrite
    /// what the chain already has") then discarded all ~20 because the live
    /// chain bottoms out at the same interpreter. See
    /// [ADR-0086](../docs/adr/0086-builtin-dynamics-are-not-closure-capture-material.md)
    /// §1.3 and [#7557](https://github.com/tokuhirom/mutsu/issues/7557).
    ///
    /// Carried only by a **flat** env (the chain's tail) and by anything
    /// derived from one: [`Self::scoped_child`] deliberately does not copy it,
    /// so the `Arc` refcount is not touched on the per-call frame path, and a
    /// chain walk reaches the tail's copy anyway.
    dyn_base: Option<Arc<DynBase>>,
}

/// Per-frame identity an [`Env`] carries beside its name map (ADR-12529
/// phase 1). It used to live in the map as `__mutsu_callable_id`,
/// `__mutsu_block_return_owner` and `__mutsu_block_return_target`, which made
/// every closure capture copy them as names and every return merge skip them
/// by name.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct FrameIds {
    /// The invocation id of the running callable (routine, method, block or
    /// closure). `return`, `leave`, `once` and flip-flops key on it.
    callable_id: Option<std::num::NonZeroI64>,
    /// For a running block: `(block id, routine id)`, the routine its `return`
    /// targets. Tagged with the block's id so a routine called from inside the
    /// block, which rebinds `callable_id`, no longer matches it (see
    /// `runtime::return_target`).
    block_return: Option<(std::num::NonZeroU64, u64)>,
}

impl FrameIds {
    pub(crate) const NONE: FrameIds = FrameIds {
        callable_id: None,
        block_return: None,
    };
}

/// A closed block tier (see [`Env::close_block_tier`]): what the block wrote by
/// name, and the enclosing env it was chained over.
pub(crate) struct BlockTier {
    /// The block's own by-name writes (every key it inserted or promoted).
    pub(crate) overlay: Arc<Tier>,
    /// Keys the block removed that the enclosing env still binds.
    pub(crate) tombstones: Option<rustc_hash::FxHashSet<Symbol>>,
    /// The enclosing env, exactly as it was handed to [`Env::open_block_tier`].
    pub(crate) parent: Env,
}

/// An import region closed (see [`Env::close_import_region`]).
pub(crate) struct ClosedImportRegion {
    /// The block tier's by-name writes.
    pub(crate) overlay: Arc<Tier>,
    /// Keys the region removed that the enclosing env still binds.
    pub(crate) tombstones: Option<rustc_hash::FxHashSet<Symbol>>,
    /// The enclosing env, as it was handed to [`Env::open_import_region`].
    pub(crate) outer: Env,
}

/// Maximum overlay chain length before [`Env::scoped_child`] flattens the parent.
/// Typical method/function nesting is a handful of tiers, well under this; only
/// deep recursion ever hits it, paying one O(env) flatten per this many frames.
const MAX_OVERLAY_DEPTH: u16 = 16;

/// The capacity a frame overlay is given on its first write (see
/// `Env::cow_mut`): room for a method frame's usual writes without regrowing
/// (7 is the most eight buckets hold).
const FRESH_OVERLAY_CAPACITY: usize = 7;

/// The next import layer id (never 0).
pub(crate) fn next_import_layer_id() -> u32 {
    static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(1);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// Process-wide shared empty overlay map for fresh scoped children. A brand-new
/// overlay is always empty, so every frame can share one allocation: the first
/// `insert` goes through `cow_mut`'s `Arc::make_mut`, which sees the shared
/// refcount and clones the (empty) map into a private one — plain
/// copy-on-write, no behavioral difference. `Env::ptr_eq` consumers are
/// unaffected: two envs sharing this map are both empty, and any write
/// un-shares the writer before it can be observed.
fn empty_overlay() -> Arc<Tier> {
    empty_overlay_ref().clone()
}

/// Borrowed access to the shared empty overlay singleton, for identity checks
/// that must not pay the `Arc` refcount round-trip a `clone` would cost.
fn empty_overlay_ref() -> &'static Arc<Tier> {
    static EMPTY: std::sync::OnceLock<Arc<Tier>> = std::sync::OnceLock::new();
    EMPTY.get_or_init(|| Arc::new(Tier::default()))
}

/// The tombstones a chain collapse (`flattened`/`filtered_flat`) must carry
/// into its flat result: keys removed somewhere in the chain that are still
/// present in the per-interpreter base tier and were not re-inserted by a
/// nearer tier.
///
/// Without a base tier there is nothing below the merged map for a tombstone to
/// hide, so the answer is `None` — which is also the answer whenever no tier in
/// the chain carries a tombstone, i.e. nearly always. The walk is O(chain
/// depth) and [`MAX_OVERLAY_DEPTH`] bounds that at 16.
fn residual_base_tombstones(
    env: &Env,
    merged: &SymMap,
    base: Option<&DynBase>,
) -> Option<rustc_hash::FxHashSet<Symbol>> {
    let base = base?;
    let mut out: Option<rustc_hash::FxHashSet<Symbol>> = None;
    let mut cur = env;
    loop {
        if let Some(tomb) = &cur.tombstones {
            for k in tomb.iter() {
                if base.contains_key(k) && !merged.contains_key(k) {
                    out.get_or_insert_with(rustc_hash::FxHashSet::default)
                        .insert(*k);
                }
            }
        }
        match &cur.parent {
            Some(parent) => cur = parent,
            None => break,
        }
    }
    out
}

/// The interned `"?FILE"` key. Interning it once keeps the maintenance hook in
/// every `Env` mutator down to a `u32` compare — see [`Env::source_file_sym`].
#[inline(always)]
fn file_key() -> Symbol {
    crate::symbol::wk::file()
}

/// Intern a `?FILE` value. A non-`Str` `?FILE` has no file symbol, matching
/// what a chain walk followed by a `ValueView::Str` match would yield.
#[inline]
fn file_sym_of(v: &Value) -> Option<Symbol> {
    match v.view() {
        crate::value::ValueView::Str(s) => Some(intern_file(s.as_str())),
        _ => None,
    }
}

/// `Symbol::intern` of a `?FILE` value, remembering the last answer: every
/// closure capture re-derives its env's file symbol, and nearly always from the
/// same file, so the repeat costs a string compare instead of a hash probe.
/// Symbols are process-global, so a per-thread memo is sound.
// Cost: O(|s|), the compare; the first sight of a file also interns it.
#[inline]
fn intern_file(s: &str) -> Symbol {
    thread_local! {
        static LAST_FILE: std::cell::Cell<Option<Symbol>> = const { std::cell::Cell::new(None) };
    }
    if let Some(sym) = LAST_FILE.with(std::cell::Cell::get)
        && sym.as_str() == s
    {
        return sym;
    }
    let sym = Symbol::intern(s);
    LAST_FILE.with(|c| c.set(Some(sym)));
    sym
}

/// A pinned overlay tier: the values an [`Env`] overlay held when
/// [`Env::pin_overlay`] was called, immutable for as long as the pin lives.
pub(crate) struct OverlayPin(Arc<Tier>);

impl OverlayPin {
    /// The pinned overlay's own binding for `key`.
    // Cost: O(1).
    pub(crate) fn get(&self, key: Symbol) -> Option<&Value> {
        self.0.get(&key)
    }
}

impl Env {
    pub(crate) fn new() -> Self {
        Self {
            inner: Arc::new(Tier::default()),
            parent: None,
            tombstones: None,
            depth: 0,
            file_sym: None,
            frame_ids: FrameIds::NONE,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        }
    }

    /// Install the per-interpreter base tier on this (flat) env — see
    /// [`Self::dyn_base`]. Called by `Interpreter::hoist_builtin_dynamics`,
    /// right after the built-in dynamics have been lifted out of the env's own
    /// map — once for an ordinary interpreter, and once more for each thread
    /// clone, which rebuilds some of them and so needs a tier of its own.
    pub(crate) fn set_dyn_base(&mut self, mut base: DynBase) {
        debug_assert!(
            !base.contains_key(&file_key()),
            "the hoist moves `*`-twigil dynamics only, never `?FILE` (whose value is cached on the env)"
        );
        // Absorb [`GLOBAL_BASE`] rather than sit beside it. The tail of a
        // lookup already paid one map probe for the process-wide tier; a
        // *second* probe for the per-interpreter one would make every env miss
        // — which is every metadata key the VM speculatively reads — more
        // expensive than before this tier existed. Merged, the tail still costs
        // exactly one probe (measured: two probes cost `word-count` ~13M Ir in
        // `Env::get_sym` alone). `GLOBAL_BASE` is a `OnceLock` installed by
        // `Interpreter::new` before any `run()`, so this copy is complete, and
        // `or_insert` keeps a hoisted dynamic ahead of it in the impossible
        // case that both hold a key.
        // The enum constants both tiers answer are not copied: every tier
        // answers them, and their symbols are born latched as env keys.
        if let Some(global) = global_base() {
            base.absorb(global);
        }
        // Same reason as `set_global_base`: this tier answers `get_sym`, so
        // every key it holds has to be latched.
        for key in base.stored_keys() {
            crate::symbol::mark_env_key(*key);
            // ADR-19638, as in `set_global_base`.
            crate::symbol::note_foreign_binding(*key);
        }
        self.dyn_base = Some(Arc::new(base));
    }

    /// Whether a lookup of `key` would reach a base-tier lazy entry that has
    /// not been built yet: no env tier anywhere in the process ever held `key`
    /// ([`crate::symbol::ever_tier_key`]), and the chain's base has it unbuilt.
    /// Such a value has never been read, so it has not been written either.
    // Cost: O(t + l), t = tiers of the chain (pointer steps only), l = lazy
    // entries.
    pub(crate) fn is_unbuilt_base_entry(&self, key: Symbol) -> bool {
        !crate::symbol::ever_tier_key(key) && self.dyn_base().is_some_and(|b| b.is_unbuilt(&key))
    }

    /// This env's per-interpreter base tier, or the one its chain bottoms out
    /// at. `None` for an env that was never given one (`Env::new()` and
    /// friends — those hold no built-in dynamics today either).
    pub(crate) fn dyn_base(&self) -> Option<&Arc<DynBase>> {
        let mut cur = self;
        while let Some(parent) = &cur.parent {
            cur = parent;
        }
        cur.dyn_base.as_ref()
    }

    /// The answer a lookup of `key` can give when no env tier anywhere in the
    /// process has ever held `key` ([`crate::symbol::ever_tier_key`] is
    /// clear): `Some(v)` with `v` the chain's base-tier entry, without walking
    /// the tiers. The walk itself could still answer `None` instead of `v` --
    /// a static link hides some base names from the running code -- so this is
    /// for a caller that accepts either, such as a memo re-check that holds for
    /// a missing binding as well as for the base one. `None` when a tier may
    /// hold `key` and only the walk can tell.
    // Cost: O(t), t = tiers of the chain (pointer steps only, no probes).
    #[inline]
    pub(crate) fn base_only_get(&self, key: Symbol) -> Option<Option<&Value>> {
        if crate::symbol::ever_tier_key(key) {
            return None;
        }
        if !crate::symbol::maybe_env_key(key) {
            return Some(None);
        }
        let mut cur = self;
        while let Some(parent) = &cur.parent {
            cur = parent;
        }
        let base = cur.base_get(key);
        debug_assert!(
            self.get_sym(key).is_none() || base.is_some(),
            "`{}` answers from a tier although nothing latched it as a tier key: a \
             tier-writing path has escaped `symbol::mark_tier_key`",
            key.as_str()
        );
        Some(base)
    }

    /// This env's own base-tier entry for `key`: the per-interpreter tier when
    /// it has one (a superset of the process-wide tier — see
    /// [`Self::set_dyn_base`]), else [`GLOBAL_BASE`]. Consults THIS env only,
    /// never the parent chain, so it is the tail half of a lookup.
    #[inline]
    fn base_get(&self, key: Symbol) -> Option<&Value> {
        match &self.dyn_base {
            Some(base) => base.get(&key),
            None => global_base().and_then(|b| b.get(&key)),
        }
    }

    /// Create a *scoped child* env: an empty overlay that reads through to
    /// `parent` (the whole caller-frame env, itself possibly scoped) and then to
    /// [`GLOBAL_BASE`]. Writes land in the (initially empty) overlay, so the
    /// inherited entries are never `make_mut`-deep-copied, and -- because the
    /// parent is the *whole* env rather than a flattened overlay -- chaining over
    /// an already-scoped env is O(1) (no per-nested-call flatten). To keep the
    /// chain from growing unbounded under deep recursion, the parent is flattened
    /// to a single tier once it reaches [`MAX_OVERLAY_DEPTH`]. See
    /// docs/vm-dual-store.md.
    pub(crate) fn scoped_child(mut parent: Env) -> Self {
        stats::record_scoped_overlay();
        // A fresh overlay is empty with no tombstones, so the child's visible
        // `?FILE` is exactly the parent's -- including on the empty-tier-reuse
        // and flatten paths below, which only skip/collapse tiers that were
        // already invisible to lookups. See `source_file_sym`.
        let file_sym = parent.file_sym;
        let frame_ids = parent.frame_ids;
        // Empty-tier reuse: a scoped parent whose overlay never received a
        // write (and has no tombstones) is invisible to lookups, so chain the
        // new child over the parent's own parent instead of stacking another
        // tier. A pure recursive function (no env-synced params, no by-name
        // writes) then runs at constant chain depth and never triggers the
        // MAX_OVERLAY_DEPTH flatten — which was measured at >40% of fib(25)
        // wall time (HashMap deep clone + drop per flatten).
        //
        // J4d: the walked-to tier is reused as its existing `Arc` (instead of
        // cloning the `Env` out and re-wrapping it in a fresh `Arc`), and the
        // new empty overlay shares the process-wide [`empty_overlay`] map
        // (copy-on-write on first insert via `cow_mut`'s `Arc::make_mut`).
        // Steady-state recursion therefore allocates nothing here — the two
        // `Arc::new`s per call were ~14% of fib with the JIT on.
        //
        // A tier carrying a closure-capture `fallback` is NOT invisible — its
        // captured names resolve through it — so it is never skipped here,
        // however empty its own overlay is.
        //
        // Nor is a routine's frame root that owns its `$_`, `$/` and `$!`
        // (`env::routine_owned`): a lookup of one stops there, which it would
        // not do past the skipped tier.
        if parent.inner.is_empty()
            && parent.tombstones.is_none()
            && parent.fallback.is_none()
            && !parent.owns_routine_state
            && parent.inner.static_link().is_none()
            && let Some(gp) = parent.parent.take()
        {
            let mut arc = gp;
            while arc.inner.is_empty()
                && arc.tombstones.is_none()
                && arc.fallback.is_none()
                && !arc.owns_routine_state
                && arc.inner.static_link().is_none()
                && let Some(gp) = &arc.parent
            {
                let gp = Arc::clone(gp);
                arc = gp;
            }
            if arc.depth >= MAX_OVERLAY_DEPTH {
                let flat = arc.flattened_recording_program_scope();
                let (flat_depth, flat_chf) = (flat.depth, flat.chain_has_fallback);
                return Self {
                    inner: empty_overlay(),
                    depth: flat_depth + 1,
                    parent: Some(Arc::new(flat)),
                    tombstones: None,
                    file_sym,
                    frame_ids,
                    frame_root: true,
                    fallback: None,
                    chain_has_fallback: flat_chf,
                    chain_has_static_link: false,
                    chain_has_routine_owner: false,
                    outer_is_unit: false,
                    outer_is_foreign_unit: false,
                    outer_is_capture: false,
                    owns_routine_state: false,
                    capture_merged: OnceLock::new(),
                    import_tag: 0,
                    frame_writes: None,
                    code_entries: None,
                    dyn_base: None,
                };
            }
            let (arc_depth, arc_chf, arc_csl, arc_cmo) = (
                arc.depth,
                arc.chain_has_fallback,
                arc.chain_has_static_link,
                arc.chain_has_routine_owner,
            );
            return Self {
                inner: empty_overlay(),
                depth: arc_depth + 1,
                parent: Some(arc),
                tombstones: None,
                file_sym,
                frame_ids,
                frame_root: true,
                fallback: None,
                chain_has_fallback: arc_chf,
                chain_has_static_link: arc_csl,
                chain_has_routine_owner: arc_cmo,
                outer_is_unit: false,
                outer_is_foreign_unit: false,
                outer_is_capture: false,
                owns_routine_state: false,
                capture_merged: OnceLock::new(),
                import_tag: 0,
                frame_writes: None,
                code_entries: None,
                dyn_base: None,
            };
        }
        let parent = if parent.depth >= MAX_OVERLAY_DEPTH {
            parent.flattened_recording_program_scope()
        } else {
            parent
        };
        let (parent_depth, parent_chf, parent_csl, parent_cmo) = (
            parent.depth,
            parent.chain_has_fallback,
            parent.chain_has_static_link,
            parent.chain_has_routine_owner,
        );
        Self {
            inner: empty_overlay(),
            depth: parent_depth + 1,
            parent: Some(Arc::new(parent)),
            tombstones: None,
            file_sym,
            frame_ids,
            frame_root: true,
            fallback: None,
            chain_has_fallback: parent_chf,
            chain_has_static_link: parent_csl,
            chain_has_routine_owner: parent_cmo,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        }
    }

    /// Open a *block tier*: an empty overlay chained directly over `parent`, so
    /// the by-name writes a lexical block makes land in a map of their own
    /// instead of in (a deep copy of) the enclosing scope. The block's exit then
    /// reads just those writes back with [`Self::close_block_tier`] — O(writes)
    /// instead of diffing the whole visible env (#9170).
    ///
    /// Unlike [`Self::scoped_child`] this never skips an empty parent tier nor
    /// flattens a deep one: the exit identifies the tier by its parent `Arc`, so
    /// the parent has to be exactly the env handed in. A chain already at
    /// [`MAX_OVERLAY_DEPTH`] is handed back as `Err` instead, and the caller
    /// falls back to its whole-env path.
    pub(crate) fn open_block_tier(parent: Env) -> Result<(Self, Arc<Env>), Env> {
        if parent.depth >= MAX_OVERLAY_DEPTH {
            return Err(parent);
        }
        let file_sym = parent.file_sym;
        let frame_ids = parent.frame_ids;
        let (parent_depth, parent_chf, parent_csl, parent_cmo) = (
            parent.depth,
            parent.chain_has_fallback,
            parent.chain_has_static_link,
            parent.chain_has_routine_owner,
        );
        let parent = Arc::new(parent);
        let child = Self {
            inner: empty_overlay(),
            depth: parent_depth + 1,
            parent: Some(Arc::clone(&parent)),
            tombstones: None,
            file_sym,
            frame_ids,
            frame_root: false,
            fallback: None,
            chain_has_fallback: parent_chf,
            chain_has_static_link: parent_csl,
            chain_has_routine_owner: parent_cmo,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        };
        Ok((child, parent))
    }

    /// Whether opening two more tiers over this env would hit the depth cap
    /// (an import region opens an import layer and a block tier).
    // Cost: O(1).
    pub(crate) fn needs_flatten_for_import_region(&self) -> bool {
        self.depth + 1 >= MAX_OVERLAY_DEPTH
    }

    /// Open an import region over `parent` (ADR-14140): an import layer with
    /// the id `id`, and above it the block tier the region's by-name writes
    /// land in. Only the returned tier holds the layer, so
    /// [`Self::insert_import_sym`] writes it in place instead of copying it.
    /// Pair with [`Self::close_import_region`]. `Err(parent)` when the chain is
    /// too deep for two more tiers; flatten it first
    /// ([`Self::needs_flatten_for_import_region`]).
    // Cost: O(1) (two `Env` handle clones and two `Arc` allocations).
    pub(crate) fn open_import_region(parent: Env, id: u32) -> Result<Env, Env> {
        if parent.needs_flatten_for_import_region() {
            return Err(parent);
        }
        let (mut layer, parent_arc) = Env::open_block_tier(parent)?;
        drop(parent_arc);
        layer.import_tag = id << 1;
        let (mut tier, layer_arc) = Env::open_block_tier(layer)?;
        drop(layer_arc);
        tier.import_tag = id << 1 | 1;
        Ok(tier)
    }

    /// Leave the import region [`Self::open_import_region`] opened: the block
    /// tier's writes and removals, and the enclosing env, with the import
    /// layer dropped. `Err(self)` when `self` is no longer that region's tier
    /// (the env was replaced wholesale while the region ran).
    // Cost: O(1) when nothing else holds the region's tiers; otherwise one
    // `Env` handle clone per tier.
    pub(crate) fn close_import_region(mut self, id: u32) -> Result<ClosedImportRegion, Env> {
        let intact = self.import_tag == id << 1 | 1
            && self.fallback.is_none()
            && self.frame_writes.is_none()
            && self
                .parent
                .as_ref()
                .is_some_and(|layer| layer.import_tag == id << 1 && layer.parent.is_some());
        if !intact {
            return Err(self);
        }
        let Some(layer_arc) = self.parent.take() else {
            return Err(self);
        };
        let overlay = std::mem::replace(&mut self.inner, empty_overlay());
        let tombstones = self.tombstones.take().map(|t| *t);
        drop(self);
        let mut layer = Arc::try_unwrap(layer_arc).unwrap_or_else(|a| (*a).clone());
        let Some(outer_arc) = layer.parent.take() else {
            return Err(layer);
        };
        let outer = Arc::try_unwrap(outer_arc).unwrap_or_else(|a| (*a).clone());
        Ok(ClosedImportRegion {
            overlay,
            tombstones,
            outer,
        })
    }

    /// Whether the chain holds the import layer `id`.
    // Cost: O(d), d = chain depth (at most `MAX_OVERLAY_DEPTH`).
    pub(crate) fn has_import_layer(&self, id: u32) -> bool {
        let mut cur = self;
        loop {
            if cur.import_tag == id << 1 {
                return true;
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => return false,
            }
        }
    }

    /// Bind `key` in the import layer `id` of the chain, shadowing whatever the
    /// tiers below it bind. `false`, having written nothing, when the chain has
    /// no such layer.
    // Cost: O(d) to find the layer, plus a copy-on-write of each tier above it
    // that a closure or a snapshot shares; d = chain depth.
    pub(crate) fn insert_import_sym(&mut self, id: u32, key: Symbol, value: Value) -> bool {
        if !self.has_import_layer(id) {
            return false;
        }
        match self.import_layer_mut(id) {
            Some(layer) => {
                layer.insert_sym(key, value);
                true
            }
            None => false,
        }
    }

    fn import_layer_mut(&mut self, id: u32) -> Option<&mut Env> {
        if self.import_tag == id << 1 {
            return Some(self);
        }
        Arc::make_mut(self.parent.as_mut()?).import_layer_mut(id)
    }

    /// What the import layer `id` binds, if the chain holds it.
    // Cost: O(d + k), d = chain depth, k = the layer's bindings.
    pub(crate) fn import_layer_entries(&self, id: u32) -> Option<Vec<(Symbol, Value)>> {
        let mut cur = self;
        loop {
            if cur.import_tag == id << 1 {
                return Some(cur.inner.iter().map(|(k, v)| (*k, v.clone())).collect());
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// The names the import layer `id` binds, if the chain holds it.
    // Cost: O(d + k), d = chain depth, k = the layer's bindings.
    pub(crate) fn import_layer_keys(&self, id: u32) -> Option<Vec<Symbol>> {
        let mut cur = self;
        loop {
            if cur.import_tag == id << 1 {
                return Some(cur.inner.keys().copied().collect());
            }
            cur = cur.parent.as_deref()?;
        }
    }

    /// Whether the import layer `id` binds `key`.
    // Cost: O(d), d = chain depth.
    pub(crate) fn import_layer_binds(&self, id: u32, key: Symbol) -> bool {
        let mut cur = self;
        loop {
            if cur.import_tag == id << 1 {
                return cur.inner.contains_key(&key);
            }
            match cur.parent.as_deref() {
                Some(parent) => cur = parent,
                None => return false,
            }
        }
    }

    /// A flat, empty env that shares the process-wide empty map instead of
    /// allocating one: a placeholder to `mem::replace` a live env with.
    pub(crate) fn empty_placeholder() -> Self {
        Self {
            inner: empty_overlay(),
            parent: None,
            tombstones: None,
            depth: 0,
            file_sym: None,
            frame_ids: FrameIds::NONE,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        }
    }

    /// Close a tier opened by [`Self::open_block_tier`]: if `self` is still that
    /// tier (its parent is `parent`, and nothing has flattened it or hung a
    /// capture fallback on it), split it into the block's own writes and the
    /// enclosing env. Otherwise the block body replaced the env wholesale, and
    /// `self` comes back unchanged in `Err` together with the enclosing env, so
    /// the caller can run its whole-env path against it.
    pub(crate) fn close_block_tier(
        mut self,
        parent: Arc<Env>,
    ) -> Result<BlockTier, Box<(Env, Env)>> {
        let ours = self.fallback.is_none()
            && self.frame_writes.is_none()
            && self
                .parent
                .as_ref()
                .is_some_and(|p| Arc::ptr_eq(p, &parent));
        let own_parent = if ours { self.parent.take() } else { None };
        let Some(own_parent) = own_parent else {
            let parent = Arc::try_unwrap(parent).unwrap_or_else(|a| (*a).clone());
            return Err(Box::new((self, parent)));
        };
        // Drop both handles on the parent before unwrapping it, so the common
        // case (nobody else kept the enclosing env alive) gets it back without
        // a clone, and its own map without a copy-on-write deep copy on the
        // first merge write.
        drop(parent);
        let parent = own_parent;
        let overlay = std::mem::replace(&mut self.inner, empty_overlay());
        let tombstones = self.tombstones.take().map(|t| *t);
        drop(self);
        let parent = Arc::try_unwrap(parent).unwrap_or_else(|a| (*a).clone());
        Ok(BlockTier {
            overlay,
            tombstones,
            parent,
        })
    }

    /// The running callable's invocation id -- see [`FrameIds::callable_id`].
    // Cost: O(1).
    #[inline]
    pub(crate) fn callable_id(&self) -> Option<i64> {
        self.frame_ids.callable_id.map(std::num::NonZeroI64::get)
    }

    /// Bind the running callable's invocation id -- see [`FrameIds`].
    // Cost: O(1).
    #[inline]
    pub(crate) fn set_callable_id(&mut self, id: i64) {
        // Ids count up from 1 (`value::next_instance_id`), so 0 means
        // "none", as it always did to the readers.
        self.frame_ids.callable_id = std::num::NonZeroI64::new(id);
    }

    /// The `(block id, routine id)` return-target record of a running block
    /// -- see [`FrameIds::block_return`].
    // Cost: O(1).
    #[inline]
    pub(crate) fn block_return(&self) -> Option<(u64, u64)> {
        self.frame_ids
            .block_return
            .map(|(owner, target)| (owner.get(), target))
    }

    // Cost: O(1).
    #[inline]
    pub(crate) fn set_block_return(&mut self, block_id: u64, target: u64) {
        self.frame_ids.block_return =
            std::num::NonZeroU64::new(block_id).map(|owner| (owner, target));
    }

    /// This env's visible `?FILE` as a `Symbol`, or `None` when `?FILE` is
    /// unset or is not a `Str`.
    ///
    /// Equivalent to `get("?FILE")` followed by `Symbol::intern`, but O(1):
    /// every `RoutineFrame` push records the call-site file (ADR-0037 Slice 1
    /// put a push on all four call paths), and resolving it through the
    /// overlay chain plus an intern of the whole path was ~5% of
    /// `benchmarks/bench-fib.raku`.
    ///
    /// The value is carried BY the env rather than mirrored on the
    /// `Interpreter` deliberately: the runtime swaps whole envs in and out at
    /// ~50 sites (`self.env = saved_env`), and an interpreter-side mirror
    /// silently went stale at every one of them. Living on `Env` makes those
    /// swaps correct for free — the answer travels with the env it describes.
    /// It is maintained by the mutators above; `Interpreter::current_source_file_sym`
    /// carries a debug assertion that re-derives it from a full chain walk on
    /// every call, so any mutator that forgets the hook fails the whole `t/`
    /// suite, which CI runs on the debug binary (ADR-0014).
    #[inline(always)]
    pub(crate) fn source_file_sym(&self) -> Option<Symbol> {
        self.file_sym
    }

    /// Re-derive [`Self::source_file_sym`] after a bulk overlay edit that may
    /// have dropped `?FILE` (`retain`, `retain_overlay`): the overlay's own
    /// entry wins, else the parent chain's.
    fn refresh_file_sym(&mut self) {
        self.file_sym = match self.inner.get(&file_key()) {
            Some(v) => file_sym_of(v),
            None if self.is_tombstoned(file_key()) => None,
            // The capture fallback is the lowest tier (see the field), so it
            // answers only when the whole chain is silent.
            None => self.parent.as_ref().and_then(|p| p.file_sym).or_else(|| {
                self.fallback
                    .as_ref()
                    .and_then(|fb| fb.get(&file_key()))
                    .and_then(file_sym_of)
            }),
        };
    }

    /// True if `key` is tombstoned (removed) in this scoped overlay.
    #[inline(always)]
    fn is_tombstoned(&self, key: Symbol) -> bool {
        self.tombstones.as_ref().is_some_and(|t| t.contains(&key))
    }

    /// True if this env has a parent tier (i.e. it is a scoped child).
    #[inline(always)]
    pub(crate) fn is_scoped(&self) -> bool {
        self.parent.is_some()
    }

    /// The flat env this chain bottoms out at: the scope every frame chained
    /// over it shares (the program scope, or the module scope a module's
    /// `sub EXPORT` runs over). `self` when this env is already flat.
    // Cost: O(d), d = chain depth (bounded by `MAX_OVERLAY_DEPTH`).
    pub(crate) fn chain_tail(&self) -> &Env {
        let mut cur = self;
        while let Some(parent) = &cur.parent {
            cur = parent;
        }
        cur
    }

    /// True when this scoped env's overlay is *exactly* the process-shared
    /// empty singleton (see [`empty_overlay`]) with no tombstones: the state a
    /// fresh `scoped_child` starts in and leaves only on the first by-name
    /// write (`cow_mut`'s `Arc::make_mut` un-shares it) or `remove`. This is
    /// the dynamic "did the frame ever write env?" latch the light-call frame
    /// reuse (ADR-0004 J4d) keys on: `true` on return proves the body wrote
    /// nothing by name, with no static analysis involved.
    #[inline(always)]
    pub(crate) fn overlay_is_shared_empty(&self) -> bool {
        self.parent.is_some()
            && self.tombstones.is_none()
            && Arc::ptr_eq(&self.inner, empty_overlay_ref())
    }

    /// The by-name writes this env's frame tier has taken since the frame that
    /// owns it opened, or `None` when they are not recorded (see
    /// [`Self::flattened_for_frame`]). Each key appears at most once (see
    /// [`Self::note_frame_write`]), and may name a key that is no longer
    /// present.
    #[inline(always)]
    pub(crate) fn frame_writes(&self) -> Option<&[Symbol]> {
        self.frame_writes.as_ref().map(|w| w.as_slice())
    }

    /// [`Self::flattened`] for the guard a full method dispatch runs before it
    /// can capture or iterate the env (`Interpreter::flatten_scoped_env`): the
    /// result is the same flat env, but it carries the collapsed tier's own
    /// by-name writes forward as a log.
    ///
    /// Why the log exists. The light-call frame-reuse unwind (ADR-0004 J4d) is
    /// O(callee writes) because a scoped env's overlay *is* the list of writes
    /// the frame made: everything in it is a callee write and everything else
    /// is out of reach in the parent tier. Flattening destroys exactly that
    /// distinction -- afterwards "the overlay" and "the whole visible scope" are
    /// the same map -- so the unwind fell back to scanning every visible name,
    /// resolving each `Symbol` to a string and asking `is_callee_local_sym`
    /// about it. Correct (a caller lexical is not a callee-local, so it
    /// survives) but O(scope) where O(callee writes) was intended, and one
    /// method dispatch put a frame in that state for the rest of its life
    /// (#7630).
    ///
    /// Recording the tier's key set here is O(overlay) -- the same size the
    /// merge itself would have been -- and [`Self::insert_sym`] /
    /// [`Self::remove_sym`] / [`Self::get_mut_sym`] extend it, so a write made
    /// *after* the flatten is logged too and the record stays complete. A bulk
    /// edit that cannot be logged key-by-key (`retain`, `values_mut`,
    /// `retain_overlay`) drops the log instead, which costs only the full scan
    /// this replaces.
    pub(crate) fn flattened_for_frame(&self) -> Self {
        // Only a scoped env has a frame tier to record: on a flat one `inner` is
        // already the whole scope, and logging that would claim every caller
        // lexical as this frame's write.
        debug_assert!(
            self.is_scoped(),
            "flattened_for_frame is the scoped-env collapse; a flat env has no tier to record"
        );
        let mut flat = self.flattened_recording_program_scope();
        // A `remove` in this tier is a write the frame made too: the unwind
        // has to consider the name even though the flatten already applied the
        // tombstone and the key is gone from the merged map.
        let tombs = self.tombstones.iter().flat_map(|t| t.iter().copied());
        let writes = crate::frame_write_log::FrameWriteLog::from_keys(
            self.inner.keys().copied().chain(tombs),
        );
        flat.frame_writes = Some(Arc::new(writes));
        flat
    }

    /// Log a by-name write against [`Self::frame_writes`], for an env that is
    /// recording them. A no-op (one predictable branch) for every other env,
    /// which is nearly all of them.
    ///
    /// Deduplicated: a key already in the log is left alone rather than
    /// appended again. The log is read as a *set* of names to consider (see
    /// [`Self::retain_frame_writes`]'s own "order does not matter" note), so a
    /// repeat entry buys nothing but size -- and a frame that writes the same
    /// handful of names in a tight loop (a `for`/`map`/`classify` body, one
    /// light-call return-merge per iteration re-touching the loop's own few
    /// lexicals) would otherwise grow this log by one entry per write, O(total
    /// writes) rather than O(distinct names written). That matters because
    /// `Arc::make_mut` below is not free once `self.env().clone()` has shared
    /// this Arc with a saved caller frame (`push_call_frame`, once per nested
    /// call): the *first* write after that share deep-copies the whole log, so
    /// an unbounded log turned every nested call inside a long-lived light-call
    /// frame into an O(log length) copy -- O(n^2) over the frame's lifetime
    /// (issue #8489). The `contains` check below is read-only (no `make_mut`,
    /// so no copy). The log is seeded with the whole collapsed frame tier, so
    /// it can hold every lexical of a large frame; past a few entries
    /// [`crate::frame_write_log::FrameWriteLog`] answers it from a hash index
    /// rather than a scan, which kept a `map` callback inside a frame of L
    /// lexicals from paying O(L) per iteration (#9173).
    // Cost: O(1) amortized.
    #[inline(always)]
    fn note_frame_write(&mut self, key: Symbol) {
        if let Some(log) = &self.frame_writes
            && log.contains(key)
        {
            return;
        }
        if let Some(log) = &mut self.frame_writes {
            Arc::make_mut(log).push(key);
        }
    }

    /// Keep [`Self::code_entries`] a superset of the overlay's code-var keys
    /// across an `insert`. A no-op — one branch on a field the insert already
    /// touched — for every env that has never been asked for the index, which
    /// is nearly all of them: only [`Self::code_env_keys`] turns the index on,
    /// and only a block-scope save/restore calls that. `Symbol::is_code_env_entry`
    /// (a thread-local memo lookup) is therefore never paid on the general
    /// insert path.
    #[inline(always)]
    fn note_code_entry(&mut self, key: Symbol) {
        if let Some(idx) = &mut self.code_entries
            && key.is_code_env_entry()
            && !idx.contains(&key)
        {
            Arc::make_mut(idx).push(key);
        }
    }

    /// The overlay keys that are code env entries — `&foo` routine bindings and
    /// their `__mutsu_callable_id::` markers (see [`Symbol::is_code_env_entry`]).
    ///
    /// These are exactly the keys a block scope has to snapshot on entry and
    /// restore on exit, so that a block-local `sub`/`my &foo` does not leak into
    /// the caller. Doing that by scanning the whole overlay twice per block was
    /// the measured cost of running a carrier block (#7575): two full env walks
    /// per `<?{ … }>` assertion evaluation, per grammar `token` body, per
    /// `where` clause. The index makes both walks O(routine bindings in scope) —
    /// zero for the overwhelmingly common scope that declares no routines.
    ///
    /// The returned list is a *superset*: a key it names may have been removed
    /// since, so read each one back through [`Self::overlay_get_sym`] rather than
    /// assuming it is present. It never misses a key that IS present.
    ///
    /// Takes `&mut self` because the first ask materializes (and memoizes) the
    /// index with one overlay scan.
    pub(crate) fn code_env_keys(&mut self) -> Arc<Vec<Symbol>> {
        let inner = &self.inner;
        self.code_entries
            .get_or_insert_with(|| {
                Arc::new(
                    inner
                        .keys()
                        .copied()
                        .filter(|k| k.is_code_env_entry())
                        .collect(),
                )
            })
            .clone()
    }

    /// Drop this env's frame-write log, for a caller that has just made a bulk
    /// edit it cannot describe key-by-key (see [`Self::frame_writes`]). A no-op
    /// for the envs — nearly all of them — that carry no log.
    #[inline]
    pub(crate) fn forget_frame_writes(&mut self) {
        self.frame_writes = None;
    }

    /// Drop `key` from this tier's overlay **without** tombstoning it, so a
    /// parent-tier binding of the same name shadows back through.
    ///
    /// This is `retain`'s per-key removal semantics ("filter my own overlay"),
    /// not `remove_sym`'s ("this name is deleted in this scope"). A block-scope
    /// restore wants the former: it undoes writes the block made to THIS tier
    /// and must leave an enclosing tier's routine binding visible.
    pub(crate) fn remove_overlay_sym(&mut self, key: Symbol) -> Option<Value> {
        if !self.inner.contains_key(&key) {
            return None;
        }
        if key == file_key() {
            self.file_sym = None;
        }
        self.note_frame_write(key);
        self.cow_mut().remove(&key)
    }

    /// Drop the frame's own by-name writes from a *flattened* env, consulting
    /// [`Self::frame_writes`] instead of scanning the whole map: the
    /// [`Self::retain_overlay`] return merge, replayed at O(frame writes) after
    /// a [`Self::flattened_for_frame`]. `keep` sees each logged key; a key it
    /// rejects is removed, the rest stay and remain logged for the enclosing
    /// frame. Does nothing when this env carries no log.
    ///
    /// Unlike `retain_overlay` this touches only the names the frame wrote, so
    /// a caller lexical that merely *looks* like a per-frame private name (a
    /// `?`-prefixed contextual var of the caller's own, swept up by the flatten)
    /// is no longer dropped along with the callee's.
    pub(crate) fn retain_frame_writes(&mut self, mut keep: impl FnMut(Symbol) -> bool) -> bool {
        // Taken, not borrowed: the `remove_sym` below would otherwise log the
        // very keys it is removing, and taking it also leaves the `Arc`
        // uniquely owned so the filter below runs in place with no allocation.
        let Some(mut writes) = self.frame_writes.take() else {
            return false;
        };
        let log = Arc::make_mut(&mut writes);
        let mut i = 0;
        while i < log.len() {
            let k = log.get(i);
            if keep(k) {
                i += 1;
            } else {
                // Order does not matter: the log is a set of names to consider,
                // read once per unwind.
                log.swap_remove(i);
                self.remove_sym(k);
            }
        }
        self.frame_writes = Some(writes);
        true
    }

    /// Filter this env's overlay in place, keeping only entries `keep` accepts,
    /// and drop any tombstones. When the overlay ends up empty it is reset to
    /// the shared empty singleton so the [`Self::overlay_is_shared_empty`] latch
    /// re-arms for the next frame-reuse call. Used by the light-call frame
    /// reuse unwind: with the caller's overlay known-empty at entry, every
    /// surviving entry is a callee write, so this is exactly the scoped-overlay
    /// return merge performed in place.
    pub(crate) fn retain_overlay(&mut self, keep: impl FnMut(&Symbol, &mut Value) -> bool) {
        self.tombstones = None;
        let map = self.cow_mut();
        map.retain(keep);
        if map.is_empty() {
            self.inner = empty_overlay();
        }
        // A wholesale filter cannot be logged key-by-key, so the frame-write
        // record (if any) is dropped rather than left stale -- see
        // `flattened_for_frame`.
        self.frame_writes = None;
        self.refresh_file_sym();
    }

    /// Collapse a scoped env into a flat (`parent=None`) env. For a flat env
    /// this is the O(1) `Arc` clone; for a scoped env it materializes
    /// `parent` merged under `overlay` (overlay shadows parent) into a fresh flat
    /// overlay. The base tier is never materialized (it stays shared). Used at
    /// every boundary that captures/clones the env so no full-view iteration
    /// consumer is starved of parent lexicals.
    pub(crate) fn flattened(&self) -> Self {
        let mut flat = self.flattened_chain();
        self.settle_routine_owned(&mut flat);
        flat
    }

    /// [`Self::flattened`] before its routine-owned fixup
    /// ([`Self::settle_routine_owned`]).
    fn flattened_chain(&self) -> Self {
        // A capture fallback is a real tier (see the field), so an env that has
        // one is never "already flat" and never collapses to its parent: the
        // general arm below layers every fallback in the chain under the
        // overlays. The latch, not a chain walk: `flattened` runs per closure
        // creation, and walking the chain to discover that there is no fallback
        // cost 0.8% of `benchmarks/bench-ctor.raku` on its own.
        //
        // A flat env is already flat even when it carries a fallback: that is a
        // layered closure capture ([`Self::layered_capture`]), whose lookups and
        // iteration both see its whole view, and folding it would copy back
        // exactly the shared system-name layers it exists not to copy (#9170).
        if self.parent.is_none() {
            return self.clone();
        }
        if self.chain_has_fallback {
            return self.flattened_with_fallbacks();
        }
        match &self.parent {
            None => self.clone(),
            // An overlay that never received a write (and holds no tombstone)
            // is invisible to lookups, so the parent's own flattening IS this
            // env's -- including `file_sym`, which `scoped_child` copies from
            // the parent for exactly this reason. Short-circuiting is not just
            // cheaper than the merge below, it is *free* when the parent is
            // already flat: an `Arc` bump instead of a whole-map clone, with
            // the copy deferred to the first write via `cow_mut`. This is the
            // same "empty tier is not a tier" rule `scoped_child` applies when
            // it chains over an empty parent instead of stacking on it.
            Some(parent) if self.inner.is_empty() && self.tombstones.is_none() => {
                let mut flat = parent.flattened();
                // The collapsed tier is this frame's and the parent's is the
                // caller's, so a frame-write log the parent happens to carry
                // describes the wrong frame: drop it. `flattened_for_frame`
                // installs this env's own (see #7630).
                flat.frame_writes = None;
                // The ids are this frame's too: a routine frame that bound
                // nothing by name (its `$_` is its root's, `env::routine_owned`)
                // is still the callable a block's `return` targets.
                flat.frame_ids = self.frame_ids;
                flat
            }
            Some(_) => {
                // Collapse the whole chain in ONE pass: clone the flat root
                // tier's map once, then layer every tier's tombstones and
                // overlay on top of it, root-ward first. Recursing through
                // `parent.flattened()` instead materialized a full copy of the
                // map at EVERY tier of the chain -- a method call two routine
                // frames deep paid two whole-scope clones for one flatten. The
                // base tier stays shared, never materialized, as before.
                let mut tiers: Vec<&Env> = Vec::new();
                let mut cur: &Env = self;
                while let Some(parent) = &cur.parent {
                    tiers.push(cur);
                    cur = parent;
                }
                let mut merged: SymMap = (**cur.inner).clone();
                for tier in tiers.into_iter().rev() {
                    // An overlay that never received a write (and holds no
                    // tombstone) is invisible to lookups.
                    if let Some(tomb) = &tier.tombstones {
                        for k in tomb.iter() {
                            merged.remove(k);
                        }
                    }
                    for (k, v) in tier.inner.iter() {
                        merged.insert(*k, v.clone());
                    }
                }
                let dyn_base = cur.dyn_base.clone();
                let any_tombstone = {
                    let mut cur = self;
                    let mut any = cur.tombstones.is_some();
                    while let Some(parent) = &cur.parent {
                        cur = parent;
                        any |= cur.tombstones.is_some();
                    }
                    any
                };
                // A tombstone that hides a base-tier dynamic has to survive the
                // collapse: the merged map does not contain the key (nothing
                // ever wrote it into an overlay), so without the tombstone the
                // base would shadow straight back through. `None` whenever the
                // chain carries no tombstone or no base tier, which is nearly
                // always.
                let tombstones = any_tombstone
                    .then(|| residual_base_tombstones(self, &merged, dyn_base.as_deref()))
                    .flatten()
                    .map(Box::new);
                Self {
                    inner: Arc::new(Tier::new(merged)),
                    parent: None,
                    tombstones,
                    depth: 0,
                    // Flattening preserves every visible value, `?FILE` included.
                    file_sym: self.file_sym,
                    frame_ids: self.frame_ids,
                    frame_root: false,
                    // The merged map is no longer any one frame's tier;
                    // `flattened_for_frame` is what records the collapsed tier's
                    // writes when a light frame needs them (#7630).
                    fallback: None,
                    chain_has_fallback: false,
                    chain_has_static_link: false,
                    chain_has_routine_owner: false,
                    outer_is_unit: false,
                    outer_is_foreign_unit: false,
                    outer_is_capture: false,
                    owns_routine_state: false,
                    capture_merged: OnceLock::new(),
                    import_tag: 0,
                    frame_writes: None,
                    code_entries: None,
                    dyn_base,
                }
            }
        }
    }

    /// Push every capture [`fallback`](Self::fallback) in this chain into
    /// `out`, lowest precedence first.
    ///
    /// Precedence among fallbacks is tail-most-wins, matching
    /// [`Self::get_sym_with_fallback`]: a closure created inside another body
    /// chains over it, and the outer capture is the enclosing lexical scope of
    /// the inner one. Writing them leaf-first here lets a later `insert`
    /// overwrite an earlier one and reproduces that.
    fn collect_fallbacks(&self, out: &mut SymMap, base: Option<&DynBase>) {
        let mut cur = self;
        loop {
            if let Some(fb) = &cur.fallback {
                for (k, v) in fb.iter() {
                    if base.is_some_and(|b| b.contains_key(k)) {
                        continue;
                    }
                    out.insert(*k, v.clone());
                }
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => return,
            }
        }
    }

    /// [`Self::collect_fallbacks`] restricted to the entries `keep` accepts.
    /// Returns whether anything was written, which is what tells the chain
    /// walk that follows whether its first tier is still the outermost one.
    ///
    /// A reject suppresses a lower-precedence fallback's entry for the same
    /// key, as it does in the chain walk: `keep` sees the value as well as the
    /// key, so two nested closures capturing one name can disagree about it.
    ///
    /// `base` is the chain tail's base tier, and a key it holds is skipped:
    /// the base beats a fallback while the chain is live ([`Self::get_sym`]
    /// probes it first), but it is carried forward rather than materialized, so
    /// writing the fallback's entry into the flat map would invert that.
    fn collect_fallbacks_filtered<F: Fn(Symbol, &Value) -> bool>(
        &self,
        out: &mut SymMap,
        keep: &F,
        base: Option<&DynBase>,
    ) -> bool {
        let mut wrote = false;
        let mut cur = self;
        loop {
            if let Some(fb) = &cur.fallback {
                for (k, v) in fb.iter() {
                    if base.is_some_and(|b| b.contains_key(k)) {
                        continue;
                    }
                    if keep(*k, v) {
                        out.insert(*k, v.clone());
                        wrote = true;
                    } else if wrote {
                        out.remove(k);
                    }
                }
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => return wrote,
            }
        }
    }

    /// [`Self::flattened`] for a chain that carries at least one capture
    /// fallback: the fallbacks go in first (they lose to every overlay in the
    /// chain), then the chain itself, root-ward first.
    ///
    /// The base tier is carried forward rather than materialized, exactly as
    /// [`Self::flattened`] does, so the fallbacks are collected *minus* the
    /// keys it holds: the base beats a fallback while the chain is live, and a
    /// flattened fallback entry would otherwise invert that.
    fn flattened_with_fallbacks(&self) -> Self {
        let mut tiers: Vec<&Env> = Vec::new();
        let mut cur: &Env = self;
        while let Some(parent) = &cur.parent {
            tiers.push(cur);
            cur = parent;
        }
        let dyn_base = cur.dyn_base.clone();
        let base_map: Option<&DynBase> = match dyn_base.as_deref() {
            Some(base) => Some(base),
            None => global_base(),
        };
        let mut merged: SymMap = SymMap::default();
        self.collect_fallbacks(&mut merged, base_map);
        for (k, v) in cur.inner.iter() {
            merged.insert(*k, v.clone());
        }
        let mut any_tombstone = false;
        for tier in tiers.into_iter().rev() {
            if let Some(tomb) = &tier.tombstones {
                any_tombstone = true;
                for k in tomb.iter() {
                    merged.remove(k);
                }
            }
            for (k, v) in tier.inner.iter() {
                merged.insert(*k, v.clone());
            }
        }
        // A tombstone that hides a base-tier dynamic has to survive the
        // collapse -- see `flattened`'s general arm, which this mirrors.
        let tombstones = any_tombstone
            .then(|| residual_base_tombstones(self, &merged, dyn_base.as_deref()))
            .flatten()
            .map(Box::new);
        Self {
            inner: Arc::new(Tier::new(merged)),
            parent: None,
            tombstones,
            depth: 0,
            file_sym: self.file_sym,
            frame_ids: self.frame_ids,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base,
        }
    }

    /// Install `view` as this env's closure-capture [`fallback`](Self::fallback).
    ///
    /// Replaces any fallback already there: a frame env belongs to exactly one
    /// call, and the merge installs it once, before the body runs.
    pub(crate) fn set_capture_fallback(&mut self, view: Arc<CaptureView>) {
        self.fallback = Some(view);
        self.chain_has_fallback = true;
        self.capture_merged = OnceLock::new();
        // A captured `?FILE` is visible through the fallback exactly as an
        // overlay one is, and `source_file_sym` is an O(1) mirror of that
        // answer, so it has to be re-derived here like any other mutator.
        if self.file_sym.is_none() {
            self.refresh_file_sym();
        }
    }

    /// Remove a fallback [`Self::set_capture_fallback`] installed on a block
    /// tier, so the tier can be closed ([`Self::close_block_tier`] refuses one
    /// that still has a fallback) and its overlay read back as the block's own
    /// writes.
    // Cost: O(1).
    pub(crate) fn clear_capture_fallback(&mut self) {
        if self.fallback.take().is_none() {
            return;
        }
        self.chain_has_fallback = self.parent.as_ref().is_some_and(|p| p.chain_has_fallback);
        self.capture_merged = OnceLock::new();
        self.refresh_file_sym();
    }

    /// This env viewed as a closure capture, for installing it as a closure
    /// frame's [`fallback`](Self::fallback): its own overlay over the layers
    /// of its own fallback, if it has one.
    ///
    /// A `SubData`'s env built by the layered capture (`Env::layered_capture`)
    /// is a flat overlay over a [`CaptureView`] of shared tiers, so its view is
    /// that overlay over those layers -- O(layers), no copy (#9170).
    ///
    /// A `Sub` built straight from a live scoped env — a `whenever` callback
    /// is (`react_whenever.rs`'s `self.env.clone()`) — also carries a
    /// fallback, because a closure frame keeps its own capture there rather
    /// than in its overlay; a callback built inside one would silently lose
    /// every name that frame captured without it. (Pinned by the three-level
    /// nested `whenever` in
    /// `t/concurrency/supply/promise-of-supply-completion.t`.)
    ///
    /// The parent CHAIN is deliberately not folded in. The per-key merge this
    /// replaces iterated the captured env's own tier only — `Env::iter` does
    /// not walk the chain — and reached chain lexicals solely through the
    /// by-name `get_sym` lookups that still stand beside it (`self`, the
    /// authoritative and owned capture lists). Folding it in here would make a
    /// closure capture strictly more than it used to.
    // Cost: O(1) for a capture with no fallback; O(l) otherwise, l = its layers.
    #[inline]
    pub(crate) fn capture_view(&self) -> Arc<CaptureView> {
        match &self.fallback {
            None => Arc::new(CaptureView::single(Arc::clone(&self.inner))),
            // A name removed from the capture after it was built (the
            // enclosing routine's `__mutsu_return_type`, `build_closure`) is a
            // tombstone over the fallback; the view hides it from the layers.
            Some(fb) => Arc::new(CaptureView::over(
                Arc::clone(&self.inner),
                fb,
                self.tombstones.as_deref(),
            )),
        }
    }

    /// Build a flat env holding exactly the entries `keep` accepts, walking
    /// every tier base-to-leaf (parents first, then each frame's tombstones,
    /// then its overlay). The visible-per-key result is identical to
    /// `self.flattened()` followed by a filtered copy — a shadowing leaf entry
    /// overwrites (or, when rejected, removes) the parent's entry, and a
    /// tombstoned key does not survive — but no intermediate whole-map clone
    /// is materialized. This is the closure-capture fast path: `flattened()`
    /// deep-clones the entire parent-chain map per call, which dominated
    /// lambda creation inside method frames (`todo/deep/closure-env-capture-cost.md`).
    /// The base tier (`GLOBAL_BASE`) is — as in `flattened()` — never
    /// materialized; it stays reachable through the flat env's tail lookup.
    pub(crate) fn filtered_flat<F: Fn(Symbol, &Value) -> bool>(&self, keep: &F) -> Env {
        /// `outermost` is true for the base of the chain -- the tier processed
        /// first, while `out` still holds nothing. A rejected or tombstoned key
        /// there cannot be shadowing an outer tier's kept entry (there is no
        /// outer tier, and a map yields each of its own keys once), so the
        /// suppressing `out.remove` is a guaranteed miss: a hash and a probe per
        /// rejected key, on the widest tier of the chain. A closure created in a
        /// sub after a bare `use Test` walked 95 visible keys and kept 31, and
        /// all 62 of its removes landed on that one tier (#7565); that capture
        /// now goes through [`Env::filtered_flat_capture`], but the shape of
        /// the saving is the same for any other wide chain this walks.
        fn collect<F: Fn(Symbol, &Value) -> bool>(
            env: &Env,
            out: &mut SymMap,
            keep: &F,
            outermost: bool,
        ) {
            let outermost = match &env.parent {
                Some(parent) => {
                    collect(parent, out, keep, outermost);
                    false
                }
                None => outermost,
            };
            if let Some(tomb) = &env.tombstones
                && !outermost
            {
                for k in tomb.iter() {
                    out.remove(k);
                }
            }
            for (k, v) in env.inner.iter() {
                if keep(*k, v) {
                    out.insert(*k, v.clone());
                } else if !outermost {
                    out.remove(k);
                }
            }
        }
        // Pre-size from the chain's total overlay count. That is an upper
        // bound on the result (`keep` can only reject entries, and a shadowing
        // leaf entry overwrites a parent's rather than adding to it), so the
        // map is allocated once instead of growing through hashbrown's
        // `reserve_rehash` ladder. This runs per closure creation -- on
        // `benchmarks/bench-ctor.raku` that was 31 inserts into a map
        // starting at zero capacity, i.e. five reallocations and ~52 entry
        // moves, on every construction.
        let mut cap = 0usize;
        // The same walk answers two more questions for free: which
        // per-interpreter base tier the chain's tail carries (ADR-0086) and
        // whether any tier holds a tombstone — so neither costs its own pass.
        let mut dyn_base = None;
        let mut any_tombstone = false;
        {
            let mut cur = Some(self);
            while let Some(env) = cur {
                cap += env.inner.len();
                if env.chain_has_fallback {
                    cap += env.fallback.as_ref().map_or(0, |fb| fb.len_upper_bound());
                }
                any_tombstone |= env.tombstones.is_some();
                dyn_base = env.dyn_base.as_ref();
                cur = env.parent.as_deref();
            }
        }
        let dyn_base = dyn_base.cloned();
        let mut out = SymMap::with_capacity_and_hasher(cap, Default::default());
        // The capture fallbacks are the lowest tiers of all, so they go in
        // first and every overlay in the chain layers over them. When one
        // contributes, the chain's own root tier is no longer the first thing
        // written and must start suppressing its rejects (`outermost=false`).
        let base_map: Option<&DynBase> = match dyn_base.as_deref() {
            Some(base) => Some(base),
            None => global_base(),
        };
        let outermost =
            !self.chain_has_fallback || !self.collect_fallbacks_filtered(&mut out, keep, base_map);
        collect(self, &mut out, keep, outermost);
        // `keep` may have rejected `?FILE`, so re-derive rather than inherit.
        let file_sym = out.get(&file_key()).and_then(file_sym_of);
        // The per-interpreter base tier rides along by reference, exactly as
        // `GLOBAL_BASE` does: it is what stops the built-in dynamics from being
        // rebuilt into every closure capture (ADR-0086). `keep` never sees them
        // and so cannot reject them — which is the point, since a capture that
        // dropped them would have to prove the caller's chain re-supplies them.
        let tombstones = any_tombstone
            .then(|| residual_base_tombstones(self, &out, dyn_base.as_deref()))
            .flatten()
            .map(Box::new);
        Self {
            inner: Arc::new(Tier::new(out)),
            parent: None,
            tombstones,
            depth: 0,
            file_sym,
            frame_ids: self.frame_ids,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base,
        }
    }

    /// [`Self::filtered_flat`] specialized for the closure capture: the keys no
    /// capture can ever keep are skipped **without being visited**, by walking
    /// each tier's [`Tier::capture_candidates`] memo instead of its whole map.
    ///
    /// `keep` therefore only has to decide the part of the capture filter that
    /// depends on which closure is being created; the key-only part lives in
    /// [`crate::env_tier::capture_never_keeps`], which is what the memo caches.
    ///
    /// Skipping a non-candidate outright — rather than rejecting it and then
    /// suppressing an outer tier's entry with `out.remove`, as
    /// [`Self::filtered_flat`] must — is sound precisely because that verdict is
    /// a pure function of the key: a key rejected on one tier was rejected on
    /// every tier, so it was never inserted into `out` and there is nothing to
    /// suppress. The candidate list is a *superset* (a removal does not prune
    /// it), so each key is looked up rather than assumed present.
    ///
    /// After a bare `use Test` this is the difference between visiting 96 keys
    /// and visiting 47 for the same 31-entry result, on every closure creation
    /// in the importing file (#7565).
    pub(crate) fn filtered_flat_capture<F: Fn(Symbol, &Value) -> bool>(
        &self,
        keep: &F,
        probe: &[Symbol],
    ) -> Env {
        fn collect<F: Fn(Symbol, &Value) -> bool>(
            env: &Env,
            out: &mut SymMap,
            keep: &F,
            probe: &[Symbol],
            outermost: bool,
        ) {
            let outermost = match &env.parent {
                Some(parent) => {
                    collect(parent, out, keep, probe, outermost);
                    false
                }
                None => outermost,
            };
            if let Some(tomb) = &env.tombstones
                && !outermost
            {
                for k in tomb.iter() {
                    out.remove(k);
                }
            }
            // The body is spelled out per arm rather than shared through a
            // closure: a capturing `FnMut` here is not inlined, and that cost
            // more per key than skipping the rejected ones saved (#7565).
            //
            // `keep` is the WHOLE filter in both arms, never-keeps included.
            // Hoisting the key-only half out of it and testing it separately
            // here looks like an obvious saving and is not: both halves start
            // by loading the key's memoized flags word, so splitting them made
            // every walked key pay that load twice — measured at +880
            // instructions per closure creation on an import-free program,
            // which is more than the memo saves on one that imports (#7565).
            match env.inner.capture_walk() {
                CaptureWalk::Entries => {
                    for (k, v) in env.inner.iter() {
                        if keep(*k, v) {
                            out.insert(*k, v.clone());
                        } else if !outermost {
                            out.remove(k);
                        }
                    }
                }
                CaptureWalk::Candidates(keys) => {
                    for &k in keys {
                        // Superset index: the key may have been removed since
                        // the memo was built.
                        let Some(v) = env.inner.get(&k) else {
                            continue;
                        };
                        if keep(k, v) {
                            out.insert(k, v.clone());
                        } else if !outermost {
                            out.remove(&k);
                        }
                    }
                    // The candidate list leaves out the plain user lexicals
                    // (`env_tier::capture_walk_skips`); the filter keeps one
                    // only when it is a free variable, and `probe` names
                    // those, so look them up instead of walking the tier.
                    for &k in probe {
                        let Some(v) = env.inner.get(&k) else {
                            continue;
                        };
                        if keep(k, v) {
                            out.insert(k, v.clone());
                        } else if !outermost {
                            out.remove(&k);
                        }
                    }
                }
            }
        }
        // Pre-size from the candidate counts rather than the whole chain's key
        // count: the rejected families are exactly what makes the two diverge
        // (36 against 96 after a bare `use Test`), and over-reserving cost a
        // 2 KiB allocation and its zeroing per closure creation.
        let mut cap = probe.len();
        // As in [`Self::filtered_flat`], the same walk also answers which
        // per-interpreter base tier the chain's tail carries (ADR-0086) and
        // whether any tier holds a tombstone.
        let mut dyn_base = None;
        let mut any_tombstone = false;
        {
            let mut cur = Some(self);
            while let Some(env) = cur {
                cap += env.inner.capture_upper_bound();
                if env.chain_has_fallback {
                    cap += env
                        .fallback
                        .as_ref()
                        .map_or(0, |fb| fb.capture_upper_bound());
                }
                any_tombstone |= env.tombstones.is_some();
                dyn_base = env.dyn_base.as_ref();
                cur = env.parent.as_deref();
            }
        }
        let dyn_base = dyn_base.cloned();
        let mut out = SymMap::with_capacity_and_hasher(cap, Default::default());
        // A closure created inside a closure body sees the outer capture
        // through its frame's fallback tier, not through an overlay, so the
        // walk has to start there or the inner closure loses every name the
        // outer one captured (ADR-0092 §4). Gated on the latch: this runs per
        // closure creation, and a chain walk that finds nothing is pure loss.
        let base_map: Option<&DynBase> = match dyn_base.as_deref() {
            Some(base) => Some(base),
            None => global_base(),
        };
        let outermost =
            !self.chain_has_fallback || !self.collect_fallbacks_filtered(&mut out, keep, base_map);
        collect(self, &mut out, keep, probe, outermost);
        // The chain's tiers overwrite its fallbacks here, so a `$/` a caller
        // or the tail binds would shadow a block's own (`env::routine_owned`).
        self.settle_captured_match_vars(&mut out);
        // The walk merged the callers' tiers too; the topic is the one the
        // chain answers, which stops at the routine that owns it
        // (`env::routine_owned`).
        if self.chain_has_routine_owner {
            let topic = crate::symbol::wk::topic();
            if let Some(v) = self.get_sym(topic)
                && keep(topic, v)
            {
                out.insert(topic, v.clone());
            }
        }
        // `keep` may have rejected `?FILE`, so re-derive rather than inherit.
        let file_sym = out.get(&file_key()).and_then(file_sym_of);
        // The per-interpreter base tier rides along by reference, exactly as
        // `GLOBAL_BASE` does: the built-in dynamics are not in any map for this
        // walk to visit, which is what stops them being rebuilt into every
        // capture (ADR-0086).
        let tombstones = any_tombstone
            .then(|| residual_base_tombstones(self, &out, dyn_base.as_deref()))
            .flatten()
            .map(Box::new);
        Self {
            inner: Arc::new(Tier::new(out)),
            parent: None,
            tombstones,
            depth: 0,
            file_sym,
            frame_ids: self.frame_ids,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base,
        }
    }

    /// The closure capture as a [`CaptureView`]-backed env: the entries `keep`
    /// accepts, exactly as [`Self::filtered_flat_capture`] would build them,
    /// without copying the system names of a wide tier (#9170).
    ///
    /// The result is a flat env whose overlay holds what is the closure's own
    /// -- its free variables (`probe`), the volatile system names
    /// ([`crate::symbol::flags::CAPTURE_VOLATILE`]: the topic, `$/`, `$!`),
    /// and every kept name of the narrow tiers at the top of the chain (a call
    /// frame's own overlay: `self`, `?CLASS`, `@_`) -- over a fallback of
    /// shared layers, one per remaining tier: that tier's memoized system
    /// names ([`Tier::capture_sys`]), with `hidden` (the closure's own
    /// parameters and locals that shadow a system name) masked out. A
    /// creating chain that itself runs over a capture fallback (a closure
    /// created inside a closure body) contributes that capture's layers too,
    /// below the chain's, exactly where [`Self::filtered_flat_capture`] layers
    /// them in.
    ///
    /// Lookup precedence inside the capture moves in one respect: a system
    /// name now resolves below the base tiers ([`GLOBAL_BASE`], the built-in
    /// dynamics) rather than above them. That is the precedence the call-time
    /// fallback (ADR-0092) has always given the whole capture.
    ///
    /// `None` when a tier of the chain carries tombstones, whose
    /// shadow-removals the layers cannot express; the caller falls back to
    /// the flat copy.
    // Cost: O(f * d + n + l), f = probed free variables, d = chain depth, n =
    // entries of the narrow top tiers (each under 32), l = layers; plus a
    // memo build O(c) for a tier whose system names changed since the last
    // capture of it, c = that tier's candidate keys.
    pub(crate) fn layered_capture<F: Fn(Symbol, &Value) -> bool>(
        &self,
        keep: &F,
        probe: &[Symbol],
        hidden: Option<Arc<rustc_hash::FxHashSet<Symbol>>>,
    ) -> Option<Env> {
        use crate::env_capture_view::Layer;
        use crate::symbol::flags;
        let mut nodes: Vec<&Env> = Vec::with_capacity(4);
        let mut cur = Some(self);
        while let Some(env) = cur {
            if env.tombstones.is_some() {
                return None;
            }
            nodes.push(env);
            cur = env.parent.as_deref();
        }
        // ADR-12529 phase 3 (#12519): a closure captures the running frame's
        // lexical scope -- its own tiers down to the frame's root and, for a
        // closure body, the capture that root holds (`fallback`) -- not the
        // caller frames chained below it. Those are the CALLER's names:
        // lexically invisible here, and the reason a capture's layer count
        // used to follow the dynamic nesting of calls. The chain's flat tail
        // stays: it is the program scope every chain bottoms out at, which
        // this phase has not yet replaced. A named sub's frame holds no
        // capture; its lexical outer is the program scope and the
        // declaration-scoped stores (unit lexicals, ADR-0024) its free
        // variables already resolve through.
        //
        // Only where the root says so: a program-scope routine
        // (`outer_is_unit`) or a closure body (it holds its capture). A named
        // sub declared inside a routine or a closure body has neither: its
        // lexical outer is the activation that declared it, which is among the
        // callers still chained here, so cutting the chain would hand a
        // closure made in the sub `Nil` for every variable of that activation.
        if let Some(frame_root) = nodes.iter().position(|env| env.frame_root)
            && frame_root + 2 < nodes.len()
            && (nodes[frame_root].outer_is_unit
                || nodes[frame_root].outer_is_foreign_unit
                || nodes[frame_root].fallback.is_some())
        {
            let tail = nodes[nodes.len() - 1];
            nodes.truncate(frame_root + 1);
            nodes.push(tail);
        }
        let mut own = SymMap::default();
        let mut layers: Vec<Layer> = Vec::new();
        // A routine's root owns its `$_`, which it has not bound when no tier
        // above holds one: the closure captures that `Any`, not the program
        // scope's topic below the root (`env::routine_owned`).
        let topic = crate::symbol::wk::topic();
        let mut past_owner = false;
        // Leaf first, so the first binding of a name is the visible one.
        for env in &nodes {
            if std::mem::take(&mut past_owner) && !own.contains_key(&topic) {
                let any = Value::package(crate::symbol::wk::any());
                if keep(topic, &any) {
                    own.insert(topic, any);
                }
            }
            past_owner = env.frame_root && env.owns_routine_state;
            let tier = &env.inner;
            for &k in probe {
                if let Some(v) = tier.get(&k)
                    && !own.contains_key(&k)
                    && keep(k, v)
                {
                    own.insert(k, v.clone());
                }
            }
            // The narrow tiers at the top of the chain are a frame's own few
            // names: copied, as before, so the closure owns (and the GC can
            // trace) what it took from its creating frame. Once one tier has
            // been layered, every tier below it must be too, or a copied
            // lower name would outrank the layer above it.
            if layers.is_empty() && tier.len() < CAPTURE_LAYER_MIN_KEYS {
                for (k, v) in tier.iter() {
                    if own.contains_key(k) || crate::env_tier::capture_walk_skips(*k) {
                        continue;
                    }
                    if keep(*k, v) {
                        own.insert(*k, v.clone());
                    }
                }
                continue;
            }
            let memo = tier.capture_sys();
            for &k in memo.volatile.iter() {
                if let Some(v) = tier.get(&k)
                    && !own.contains_key(&k)
                    && keep(k, v)
                {
                    own.insert(k, v.clone());
                }
            }
            debug_assert!(
                memo.volatile
                    .iter()
                    .all(|k| k.flags() & flags::CAPTURE_VOLATILE != 0)
            );
            if !memo.sys.is_empty() {
                layers.push(Layer::shared(Arc::clone(&memo.sys), hidden.clone(), true));
            }
        }
        // `$/` and `$!` as the creating frame sees them, not a binding the
        // tail holds below a block's capture fallback (`env::routine_owned`).
        self.settle_captured_match_vars(&mut own);
        // A chain's capture fallbacks resolve below the whole chain, the
        // rootmost one winning (see `get_sym`), so they go in rootmost first.
        if self.chain_has_fallback {
            for env in nodes.iter().rev() {
                let Some(fb) = &env.fallback else {
                    continue;
                };
                for layer in fb.layers() {
                    if layer.shared {
                        let hidden = match (&layer.hidden, &hidden) {
                            (None, h) | (h, None) => h.clone(),
                            (Some(a), Some(b)) => Some(Arc::new(a.union(b).copied().collect())),
                        };
                        layers.push(Layer::shared(Arc::clone(&layer.tier), hidden, false));
                        continue;
                    }
                    // Another capture's own tier: filtered for this closure
                    // like any tier of the chain, which it was not built for.
                    let mut kept = SymMap::default();
                    for (k, v) in layer.tier.iter() {
                        if layer.hidden.as_ref().is_some_and(|h| h.contains(k)) {
                            continue;
                        }
                        if keep(*k, v) {
                            kept.insert(*k, v.clone());
                        }
                    }
                    if !kept.is_empty() {
                        layers.push(Layer::open(Arc::new(Tier::new(kept))));
                    }
                }
            }
        }
        let dyn_base = nodes.last().and_then(|root| root.dyn_base.clone());
        let layers = crate::env_capture_view::compact_layers(layers);
        stats::record_capture(own.len(), layers.len());
        let fallback = (!layers.is_empty()).then(|| Arc::new(CaptureView::new(layers)));
        let mut env = Self {
            inner: Arc::new(Tier::new(own)),
            parent: None,
            tombstones: None,
            depth: 0,
            file_sym: None,
            frame_ids: self.frame_ids,
            frame_root: false,
            chain_has_fallback: fallback.is_some(),
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            fallback,
            frame_writes: None,
            code_entries: None,
            dyn_base,
        };
        env.refresh_file_sym();
        Some(env)
    }

    /// Overlay-only iterator: yields exactly this frame's own writes (the
    /// callee's overlay), excluding parent and base tiers. This is what a
    /// merge-back wants -- the keys the callee actually wrote.
    pub(crate) fn overlay_iter(&self) -> std::collections::hash_map::Iter<'_, Symbol, Value> {
        self.inner.iter()
    }

    /// Overlay-only lookup: like `get`, but never walks the parent chain or
    /// base tier. Used where a caller-frame value of the same name must not
    /// be mistaken for a write this frame made itself.
    pub(crate) fn overlay_get(&self, key: &str) -> Option<&Value> {
        self.inner.get(&Symbol::intern(key))
    }

    /// Symbol-keyed twin of [`Self::overlay_get`] — avoids re-interning on a hot
    /// per-opcode read that already has a pre-interned `Symbol` in hand (see
    /// `exec_get_local_op`'s lazy-sync check).
    pub(crate) fn overlay_get_sym(&self, key: Symbol) -> Option<&Value> {
        self.inner.get(&key)
    }

    /// Pin this env's own overlay tier so a later [`Self::overlay_unchanged_since`]
    /// can prove that nothing wrote to it, and so the pre-call values stay
    /// readable through [`OverlayPin::get`] without having been copied.
    ///
    /// The pin holds a second strong reference, so every write to the overlay
    /// while it is held goes through the copy-on-write path and leaves the
    /// pinned tier untouched: pointer equality of the two tiers is then an
    /// exact "no entry was added, removed or changed". `None` for a flat env
    /// over a capture fallback, whose iteration is a merged view the overlay
    /// alone does not describe.
    // Cost: O(1), one Arc bump.
    pub(crate) fn pin_overlay(&self) -> Option<OverlayPin> {
        self.fallback
            .is_none()
            .then(|| OverlayPin(Arc::clone(&self.inner)))
    }

    /// Whether the overlay still is the tier `pin` was taken from.
    // Cost: O(1).
    pub(crate) fn overlay_unchanged_since(&self, pin: &OverlayPin) -> bool {
        self.fallback.is_none() && Arc::ptr_eq(&self.inner, &pin.0)
    }

    /// Check whether two `Env` values point to the same underlying overlay map.
    /// Note: this compares the overlay only; two scoped envs sharing an overlay
    /// but differing in parent would compare equal (callers that rely on ptr_eq
    /// to detect "no writes happened" only ever use it on flat envs).
    pub(crate) fn ptr_eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.inner, &other.inner)
    }

    #[inline(always)]
    pub fn get(&self, key: &str) -> Option<&Value> {
        self.get_sym(Symbol::intern(key))
    }

    /// [`Self::get`] for a caller that *may* already hold the key's `Symbol` —
    /// a compiled slot whose `locals_sym` entry exists, or a hand-built chunk
    /// where it does not. Saves the re-hash on the common (pre-interned) side
    /// without forcing every such call site to spell the `match` out (#7736).
    #[inline]
    pub(crate) fn get_for(&self, key: &str, key_sym: Option<Symbol>) -> Option<&Value> {
        match key_sym {
            Some(sym) => {
                // Compared as strings, not by re-interning `key`: interning is
                // injective, so `sym.as_str() == key` is exactly
                // `Symbol::intern(key) == sym` -- and it does not add a
                // debug-only `Symbol::intern` call that the release build never
                // makes, which would distort `symbol::intern_calls()` (the
                // counter `tests/closure_call_intern_budget.rs` pins).
                debug_assert_eq!(sym.as_str(), key);
                self.get_sym(sym)
            }
            None => self.get(key),
        }
    }

    /// [`Self::contains_key`] for a caller that *may* already hold the key's
    /// `Symbol` — the [`Self::get_for`] treatment for the membership probe.
    #[inline]
    pub(crate) fn contains_key_for(&self, key: &str, key_sym: Option<Symbol>) -> bool {
        match key_sym {
            Some(sym) => {
                // See `get_for` for why this compares strings.
                debug_assert_eq!(sym.as_str(), key);
                self.contains_key_sym(sym)
            }
            None => self.contains_key(key),
        }
    }

    /// Look `key` up in this env: overlay, then the parent chain, then the base
    /// tier (then any capture fallback).
    ///
    /// Answers `None` without touching a single map when `key` has never been
    /// an env key anywhere in the process. That case is not a curiosity — it is
    /// the VM's *dominant* lookup. Every `my`, every store and every call entry
    /// speculatively probes a handful of `__mutsu_*` metadata keys derived from
    /// the variable's own name (`MetaNs`), and a program that uses one
    /// namespace for one variable pays the full walk for that namespace on
    /// *every other* variable too, because the per-namespace latches in this
    /// module are process-global booleans. `maybe_env_key` is the same idea
    /// made exact: per name, not per namespace.
    ///
    /// A miss is the expensive direction — it walks every tier, the base, and
    /// each capture fallback before it can say `None` — so this is the one
    /// early-out worth having.
    #[inline]
    pub fn get_sym(&self, key: Symbol) -> Option<&Value> {
        // The running frame's own overlay first. A name it owns answers here,
        // and asking the filter before it would tax every ordinary lexical read
        // with a question only a *miss* needs answered — measured at ~31 Ir per
        // iteration of a typed-native loop, whose probes are all for keys that
        // do exist (`my int $i` really does create `__mutsu_type::$i`).
        if let Some(v) = self.inner.get(&key) {
            return Some(v);
        }
        let probe = crate::symbol::env_key_probe(key);
        if probe == crate::symbol::EnvKeyProbe::Absent {
            debug_assert!(
                self.get_sym_walk(key).is_none(),
                "`{}` is in an env although nothing latched it as an env key: a \
                 key-adding path has escaped `symbol::mark_env_key`, and this \
                 early-out is now silently hiding real bindings",
                key.as_str()
            );
            return None;
        }
        if self.chain_has_routine_owner && probe == crate::symbol::EnvKeyProbe::RoutineOwned {
            return self.get_routine_owned_sym(key);
        }
        // Debug builds only: in a release build a call here, however cold,
        // cost +0.4% Ir on a closure-heavy parse by changing how this hottest
        // lookup is inlined. The counter is a VM event, identical in both
        // builds, so the debug build is where it is read.
        #[cfg(debug_assertions)]
        if stats::enabled() {
            stats::record_chain_walk(self, key);
        }
        self.get_sym_walk(key)
    }

    /// [`Self::get_sym`] without the never-an-env-key filter — the walk itself.
    #[inline]
    fn get_sym_walk(&self, key: Symbol) -> Option<&Value> {
        // One predictable branch for every env in the process that has no
        // capture below it, which is nearly all of them. The fallback walk is
        // a separate copy of this loop rather than a flag inside it, so the
        // common path pays no per-tier test.
        if self.chain_has_fallback | self.chain_has_static_link {
            return self.get_sym_with_fallback(key);
        }
        // Walk the parent chain (each tier may itself be scoped) as a LOOP, not
        // a recursion. It used to be a self-call in tail position, which the
        // optimizer turned into this loop for free — but a capture `fallback`
        // has to be consulted *after* the chain misses, and the smallest
        // expression of that ("recurse, then check my own fallback") puts work
        // after the call and costs a real stack frame per tier. Measured at
        // +1 591 instructions per iteration of #7565's loop, which was most of
        // what dropping the per-key capture merge had just saved. Spelling the
        // walk out keeps the chain cost exactly what it was and moves the
        // fallback onto its own pass.
        let mut cur = self;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            // A tombstoned key is deleted in this scope: do not fall through to
            // the parent, the base tier, or a fallback.
            if cur.is_tombstoned(key) {
                return None;
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => break,
            }
        }
        // Chain tail: one base-tier probe, on the tier the loop walked to
        // rather than on `self`. The per-interpreter tier (built-in dynamics,
        // ADR-0086) is a superset of the process-wide one, so an env that has
        // it needs no second look at `GLOBAL_BASE` — see
        // [`Self::set_dyn_base`].
        cur.base_get(key)
    }

    /// [`Self::get_sym`] for a chain that carries a capture
    /// [`fallback`](Self::fallback), which is only ever a frame executing a
    /// closure, or a static link (`Tier::static_link`), which only a frame
    /// that looks names up reflectively has (ADR-12529 phase 3).
    ///
    /// The fallback tiers are below the base, so this cannot answer from one
    /// until the whole chain and the base have missed — but it collects them in
    /// the SAME walk rather than making a second pass, because a miss is the
    /// common outcome here (every speculative metadata probe) and walking twice
    /// for it cost more than the capture merge this replaces ever did.
    fn get_sym_with_fallback(&self, key: Symbol) -> Option<&Value> {
        self.walk_with_fallback(key, None)
    }

    /// [`Self::get_sym_with_fallback`]'s walk. With `follow`, `key` is the
    /// record of the variable `follow` and the walk ends at the running
    /// routine's frame root (see `env::record_lookup`).
    fn walk_with_fallback(&self, key: Symbol, follow: Option<Symbol>) -> Option<&Value> {
        let mut cur = self;
        // Tail-most wins, so keep overwriting: a closure created inside another
        // closure's body chains over it, and the outer capture is the enclosing
        // lexical scope of the inner one.
        let mut found = None;
        // Only the frame the lookup starts in has a say in where its lexicals
        // continue: its root is the first one the walk meets. A caller
        // frame's static link describes the caller's scope, not this one's, so
        // a closure called from a linked routine still walks on past it.
        let mut origin_root_seen = false;
        loop {
            if let Some(v) = cur.inner.get(&key) {
                return Some(v);
            }
            if cur.is_tombstoned(key) {
                return None;
            }
            if let Some(fb) = &cur.fallback {
                // A layered capture's own system-name layers resolve above
                // the base, as its flat copy did (`Layer::above_base`). Only
                // a flat env -- the chain's tail -- carries them.
                if fb.has_above_base()
                    && cur.parent.is_none()
                    && let Some(v) = fb.get_above_base(&key)
                {
                    return Some(v);
                }
                if let Some(v) = fb.get_below_base(&key) {
                    found = Some(v);
                }
            }
            if cur.frame_root && !origin_root_seen {
                origin_root_seen = true;
                if let Some(v) = cur.static_capture_hit(key) {
                    return Some(v);
                }
                if cur.static_hides(key) {
                    // A program-scope binding the running code cannot see:
                    // the lookup ends with what a capture gave (#13604).
                    return found;
                }
                if let Some(v) = cur.closure_outer_hit(key) {
                    return Some(v);
                }
                if cur.closure_outer_ends(key) {
                    return found;
                }
                // A closure whose capture holds the variable takes the
                // variable's record from that capture too, never from the
                // frames that happen to call it (ADR-13757).
                if let Some(subject) = key.shadow_meta_subject()
                    && cur
                        .fallback
                        .as_deref()
                        .is_some_and(|fb| fb.get(&subject).is_some())
                {
                    return found;
                }
                // A variable's record follows the variable: it takes the link
                // only when the program scope binds the variable and the frame
                // either does not or holds that same container (an element
                // store seeds a captured cell's container under its name). A
                // record of a variable the frame binds to something else (a
                // sigilless alias's mirror) or does not bind yet keeps the
                // walk it had; the running code's own untyped locals no
                // longer ask (`DeclaredConstraint::Untyped`, ADR-13757).
                if let Some(outer) = cur.static_skip(key)
                    && key.shadow_meta_subject().is_none_or(|subject| {
                        outer.get_sym(subject).is_some_and(|theirs| {
                            self.get_sym_in_frame(subject)
                                .is_none_or(|mine| same_variable(mine, theirs))
                        })
                    })
                {
                    cur = outer;
                    continue;
                }
                // A routine's record is the variable's own, and the variable is
                // not reached through the frames that called it (ADR-13757
                // step 4): a caller's `my Int @x` says nothing about this
                // code's `@x`. A sigilless alias parameter carries its
                // source's record under its own name (the binder writes it,
                // `alias_param_declared_type`). A frame with no outer of its
                // own is a block or closure running inside the frame below it,
                // whose records are its scope, so those keep the walk.
                if follow.is_some() && cur.has_static_outer() {
                    return found;
                }
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => break,
            }
        }
        cur.base_get(key).or(found)
    }

    /// Whether this frame root has a lexical outer of its own (a static link
    /// or the program scope) that its caller frames are not part of. A frame
    /// without one is a closure or block whose lexical outer IS the frame that
    /// ran it, so the frames below it are its scope, not unrelated callers.
    // Cost: O(1).
    #[inline]
    fn has_static_outer(&self) -> bool {
        self.outer_is_unit || self.inner.static_link().is_some()
    }

    #[inline]
    pub fn contains_key(&self, key: &str) -> bool {
        self.contains_key_sym(Symbol::intern(key))
    }

    /// Membership probe, with the same never-an-env-key early-out as
    /// [`Self::get_sym`] — see there for why it is worth having.
    #[inline]
    pub fn contains_key_sym(&self, key: Symbol) -> bool {
        // Own overlay first — see [`Self::get_sym`].
        if self.inner.contains_key(&key) {
            return true;
        }
        let probe = crate::symbol::env_key_probe(key);
        if probe == crate::symbol::EnvKeyProbe::Absent {
            debug_assert!(
                !self.contains_key_sym_walk(key),
                "`{}` is in an env although nothing latched it as an env key",
                key.as_str()
            );
            return false;
        }
        if self.chain_has_routine_owner && probe == crate::symbol::EnvKeyProbe::RoutineOwned {
            return self.get_routine_owned_sym(key).is_some();
        }
        // Debug builds only — see `get_sym`.
        #[cfg(debug_assertions)]
        if stats::enabled() {
            stats::record_chain_walk(self, key);
        }
        self.contains_key_sym_walk(key)
    }

    /// [`Self::contains_key_sym`] without the filter — the walk itself.
    #[inline]
    fn contains_key_sym_walk(&self, key: Symbol) -> bool {
        if self.chain_has_fallback | self.chain_has_static_link {
            return self.get_sym_with_fallback(key).is_some();
        }
        // Loop, not recursion — see `get_sym` for why.
        let mut cur = self;
        loop {
            if cur.inner.contains_key(&key) {
                return true;
            }
            if cur.is_tombstoned(key) {
                return false;
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => break,
            }
        }
        // Chain tail: one base-tier probe, on the tier the loop walked to --
        // see `get_sym`.
        cur.base_get(key).is_some()
    }

    /// True if `key` is declared in THIS frame's own overlay tier specifically
    /// -- unlike [`contains_key`](Self::contains_key)/[`contains_key_sym`](Self::contains_key_sym),
    /// this does NOT walk the parent chain or fall through to the global base.
    ///
    /// A saved call frame's "propagate a promoted `ContainerRef` cell to every
    /// ancestor frame that owns this lexical" writeback (the `:=`/box-on-capture
    /// paths in `vm_var_assign_set_local.rs`/`vm_var_assign_coerce.rs`/
    /// `vm_exec_dispatch.rs`/`vm_env_helpers.rs`) must use this, not the
    /// chain-walking `contains_key`: a frame merely being able to *see* a name
    /// through its parent chain does not mean that frame *declares* it, and for
    /// a name that is essentially always chain-visible (the topic `$_`, `$!`)
    /// the chain-walking check is true for nearly every frame on the call
    /// stack, corrupting each one's own overlay with the bound cell.
    #[inline]
    pub fn contains_key_own_tier(&self, key: &str) -> bool {
        self.inner.contains_key(&Symbol::intern(key))
    }

    /// Copy-on-write access to the inner map for mutation. Equivalent to
    /// `Arc::make_mut`, but when stats are enabled it records an actual
    /// O(env_size) deep copy whenever the env is shared (the real dual-store
    /// cost; see docs/vm-dual-store.md and `stats::record_env_deep_copy`).
    #[inline]
    fn cow_mut(&mut self) -> &mut Tier {
        if stats::enabled() && Arc::strong_count(&self.inner) > 1 {
            stats::record_env_deep_copy(self.inner.len());
        }
        if self.fallback.is_some() {
            self.capture_merged.take();
        }
        // A fresh frame overlay shares the process-wide empty map until its
        // first write. Copying that empty map gave the overlay no capacity, so
        // a method frame's first few writes (parameters, class-body statics,
        // role bindings) regrew it three times; it starts with room for them
        // instead (#18274).
        if Arc::ptr_eq(&self.inner, empty_overlay_ref()) {
            self.inner = Arc::new(Tier::new(SymMap::with_capacity_and_hasher(
                FRESH_OVERLAY_CAPACITY,
                Default::default(),
            )));
        }
        Arc::make_mut(&mut self.inner)
    }

    /// The tier iteration shows: the overlay, except for a flat env over a
    /// capture fallback (a layered closure capture), whose iteration must see
    /// the whole capture -- every consumer that walks a `SubData`'s env by
    /// iteration was written against a flat copy that held it all (#9170).
    /// A scoped env (a call frame) iterates its own overlay only, as always.
    // Cost: O(1) once built; the build is O(e), e = the capture's entries.
    #[inline]
    fn iter_tier(&self) -> &Tier {
        self.iter_tier_arc()
    }

    fn iter_tier_arc(&self) -> &Arc<Tier> {
        match &self.fallback {
            Some(fb) if self.parent.is_none() => self.capture_merged.get_or_init(|| {
                let base = match self.dyn_base.as_deref() {
                    Some(base) => Some(base),
                    None => global_base(),
                };
                let mut merged: SymMap = fb.fold_over_base(base);
                for (k, v) in self.inner.iter() {
                    merged.insert(*k, v.clone());
                }
                if let Some(tomb) = &self.tombstones {
                    for k in tomb.iter() {
                        if !self.inner.contains_key(k) {
                            merged.remove(k);
                        }
                    }
                }
                Arc::new(Tier::new(merged))
            }),
            _ => &self.inner,
        }
    }

    /// Visit the visible entries of a closure's captured env without folding
    /// its layers into one map: every entry of its own tier and of the
    /// capture's own (non-shared) layers, and from each shared system-name
    /// layer only the keys `pick` returns for it. Each name is visited once,
    /// with the value [`Self::iter`] would show for it -- the highest layer
    /// that answers wins, a tombstone or a layer's hidden set passes the name
    /// on, and a layer resolving below the base tiers does not answer for a
    /// name the base holds. `false` (nothing visited) when this env is not a
    /// capture -- a chain, or no fallback; the caller walks [`Self::iter`].
    ///
    /// An inline map/grep plan walks a capture this way, so that a wide shared
    /// layer -- every system name of a module's scope -- costs it the keys it
    /// can keep, not a visit to each, and no merged copy (#19352).
    // Cost: O(o + Σ p), o = entries of the own tier and own layers, p = keys
    // `pick` returns per shared layer.
    pub(crate) fn for_each_capture_entry_sparse(
        &self,
        pick: &dyn Fn(&Tier) -> Vec<Symbol>,
        out: &mut dyn FnMut(Symbol, &Value),
    ) -> bool {
        let Some(fb) = &self.fallback else {
            return false;
        };
        if self.parent.is_some() {
            return false;
        }
        let base = match self.dyn_base.as_deref() {
            Some(base) => Some(base),
            None => global_base(),
        };
        let mut seen: rustc_hash::FxHashSet<Symbol> = rustc_hash::FxHashSet::default();
        for (k, v) in self.inner.iter() {
            seen.insert(*k);
            out(*k, v);
        }
        if let Some(tomb) = &self.tombstones {
            seen.extend(tomb.iter().copied());
        }
        for layer in fb.layers() {
            let mut visit = |k: Symbol| {
                if layer.hidden.as_ref().is_some_and(|h| h.contains(&k)) {
                    return;
                }
                if !layer.above_base && base.is_some_and(|b| b.contains_key(&k)) {
                    return;
                }
                let Some(v) = layer.tier.get(&k) else {
                    return;
                };
                if seen.insert(k) {
                    out(k, v);
                }
            };
            if layer.shared {
                for k in pick(&layer.tier) {
                    visit(k);
                }
            } else {
                for k in layer.tier.keys() {
                    visit(*k);
                }
            }
        }
        true
    }

    /// This env's own overlay map, never folded over a capture fallback —
    /// for the GC, whose edges are exactly the values this env owns (a shared
    /// capture layer is an external holder; see `SubData`'s `Trace`).
    pub(crate) fn overlay_values(&self) -> std::collections::hash_map::Values<'_, Symbol, Value> {
        self.inner.values()
    }

    /// Reserve room in this env's own overlay for `additional` more entries.
    ///
    /// A method frame's overlay starts empty and immediately takes a known,
    /// fixed set of entry-time writes (`self`, `?CLASS`, the topic, `$!`, the
    /// callable id, then one per bound parameter), which otherwise walk
    /// hashbrown's `reserve_rehash` growth ladder — 0 -> 3 -> 7 -> 14 — on
    /// every single call. The caller knows the count, so it can pay one
    /// allocation instead. Takes the copy-on-write path exactly as the first
    /// `insert` would, so this does not bring a deep copy forward.
    pub(crate) fn reserve(&mut self, additional: usize) {
        self.cow_mut().reserve(additional);
    }

    /// Clear a tombstone for `key` (it is being re-inserted, so it is no longer
    /// deleted in this scope). No-op for flat envs / un-tombstoned keys.
    #[inline(always)]
    fn untombstone(&mut self, key: Symbol) {
        if let Some(t) = &mut self.tombstones {
            t.remove(&key);
        }
    }

    #[inline]
    pub fn insert(&mut self, key: String, value: Value) -> Option<Value> {
        note_env_key(&key);
        let sym = Symbol::intern(&key);
        self.insert_sym(sym, value)
    }

    /// [`Self::insert_sym`] for a caller whose key symbol was pre-interned but
    /// whose key may belong to one of the families [`note_env_key`] latches
    /// (a `__mutsu_*` metadata key, a `^`-twigil placeholder).
    ///
    /// The plain symbol entry point deliberately skips that latch — its callers
    /// pass ordinary lexical names, none of which arm a flag — so a site that
    /// replaces a by-name [`Self::insert`] must come here instead to keep the
    /// flags monotonic. Resolving the symbol is a cached array read, so this is
    /// still far cheaper than rebuilding the `String` key and re-interning it
    /// (#7736).
    #[inline]
    pub(crate) fn insert_sym_noting(&mut self, key: Symbol, value: Value) -> Option<Value> {
        note_env_key(key.as_str());
        self.insert_sym(key, value)
    }

    /// [`Self::insert`] for a caller that *may* already hold the key's
    /// `Symbol` — the [`Self::get_for`] treatment for the write side. The
    /// `Symbol` arm also skips the `key.to_string()` the by-name form needs.
    #[inline]
    pub(crate) fn insert_for(
        &mut self,
        key: &str,
        key_sym: Option<Symbol>,
        value: Value,
    ) -> Option<Value> {
        match key_sym {
            Some(sym) => {
                // See `get_for` for why this compares strings.
                debug_assert_eq!(sym.as_str(), key);
                self.insert_sym(sym, value)
            }
            None => self.insert(key.to_string(), value),
        }
    }

    /// [`Self::insert_sym`] for a re-registration that usually writes back
    /// what is already there (a typed `my` in a loop body re-registers the
    /// same shared constraint value every iteration, #11467). The
    /// bookkeeping runs as for any insert; only the map write — and the
    /// copy-on-write of a shared tier it may force — is skipped when this
    /// tier already binds `key` to this very value (same NaN-box bits, so the
    /// same immediate or the same allocation).
    ///
    /// Unlike `insert_sym_noting` it never runs `note_env_key`, so the key
    /// must be one whose family arms no latch (`__mutsu_type::<name>`, the
    /// typed-`my` registration): that spares the symbol-table lookup of its
    /// spelling and the prefix chain on every re-registration (#12151).
    // Cost: O(1), one probe of the own tier, plus `insert_sym` on a change.
    pub(crate) fn insert_sym_unless_same(&mut self, key: Symbol, value: Value) {
        if self
            .inner
            .get(&key)
            .is_some_and(|cur| cur.nanbox_bits() == value.nanbox_bits())
        {
            self.untombstone(key);
            self.note_frame_write(key);
            self.note_code_entry(key);
            return;
        }
        self.insert_sym(key, value);
    }

    pub fn insert_sym(&mut self, key: Symbol, value: Value) -> Option<Value> {
        if key == file_key() {
            self.file_sym = file_sym_of(&value);
        }
        // Latch the "someone rebound `&return`" flag here (see
        // [`RETURN_REBOUND_SEEN`]): this is the single funnel every env insert
        // passes through, so no creation site can slip past it.
        if key == crate::symbol::wk::rebound_return() {
            RETURN_REBOUND_SEEN.store(true, Ordering::Relaxed);
            crate::spec_gate::note_change();
        }
        self.untombstone(key);
        self.note_frame_write(key);
        self.note_code_entry(key);
        self.cow_mut().insert(key, value)
    }

    /// Assign a *value* to `key`, writing **through** a shared `ContainerRef`
    /// cell if the name is currently bound to one. [`insert`](Self::insert)
    /// replaces the binding itself, which is right for `:=` and for a fresh
    /// `my`, but wrong for the runtime writeback paths (`$o.attr = v`,
    /// `$s.substr-rw(...) = v`, ...): those assign to the container the name
    /// already denotes, so replacing a cell with a bare value silently
    /// un-shares every alias of it.
    ///
    /// This is what made a `supply` block's lexical revert between `whenever`
    /// invocations: the block's `my $request` is promoted to a cell so all the
    /// callbacks share one binding (`share_supply_block_lexicals`), but
    /// `$request.method = ...` in the callback body replaced that cell with a
    /// plain value in the callback's own env. A nested `sub`'s later
    /// `$request = Request.new` then wrote the cell nobody read any more, so
    /// the next invocation saw the previous request object and appended the
    /// second request's headers to it (Cro could not serve pipelined requests).
    pub fn insert_through(&mut self, key: String, value: Value) {
        note_env_key(&key);
        self.insert_through_sym(Symbol::intern(&key), value);
    }

    /// Symbol-keyed [`insert_through`](Self::insert_through).
    pub fn insert_through_sym(&mut self, key: Symbol, value: Value) {
        if let Some(existing) = self.get_sym(key)
            && let crate::value::ValueView::ContainerRef(cell) = existing.view()
        {
            let cell = cell.clone();
            if key == file_key() {
                self.file_sym = file_sym_of(&value);
            }
            cell.store(value);
            return;
        }
        self.insert_sym(key, value);
    }

    pub fn remove(&mut self, key: &str) -> Option<Value> {
        self.remove_sym(Symbol::intern(key))
    }

    /// Drop this tier's own entry or tombstone for `key` so that whatever the
    /// parent chain or base tier holds shows through again. Unlike
    /// [`Self::remove_sym`] the name is no longer deleted in this scope.
    // Cost: O(1) expected.
    pub fn unshadow_sym(&mut self, key: Symbol) {
        if !self.inner.contains_key(&key) && !self.is_tombstoned(key) {
            return;
        }
        self.note_frame_write(key);
        if self.inner.contains_key(&key) {
            self.cow_mut().remove(&key);
        }
        self.untombstone(key);
    }

    /// Hide a lexical that belongs to a deeper source scope while a handler
    /// executes with the environment captured at its installation site.
    /// Unlike `remove_sym`, the mask is needed even when the captured parent
    /// has no such key: a static fallback may otherwise find the later binding.
    // Cost: O(1) expected.
    pub(crate) fn mask_sym(&mut self, key: Symbol) {
        crate::symbol::mark_tier_key(key);
        self.cow_mut().remove(&key);
        self.tombstones
            .get_or_insert_with(Default::default)
            .insert(key);
    }

    pub fn remove_sym(&mut self, key: Symbol) -> Option<Value> {
        if key == file_key() {
            // Flat: the key is gone. Scoped: the tombstone below stops the
            // parent tier shadowing through. Either way nothing is visible.
            self.file_sym = None;
        }
        // Absent from a flat env's overlay: nothing to remove and no parent tier
        // to tombstone, so the result is `None` either way. Bail before
        // `cow_mut()`, whose `Arc::make_mut` costs an atomic RMW -- and a full
        // map clone whenever the env is shared (a live closure/`saved_env` holds
        // a handle). Every `my` declaration speculatively removes several
        // metadata keys that the common program never creates, so this no-op
        // removal is on the hottest declaration path in the VM.
        //
        // Unchanged by the per-interpreter base tier (ADR-0086): a flat env's
        // `remove` still never tombstones, so it costs no base probe here. The
        // effect on a key the tier also holds is to *un-shadow* it — the
        // overlay entry goes and the seeded value below shows through — which
        // is what a tier below an overlay means, and what `GLOBAL_BASE` has
        // always done for a flat env's enum constants.
        if self.parent.is_none() && self.fallback.is_none() && !self.inner.contains_key(&key) {
            return None;
        }
        self.note_frame_write(key);
        let from_overlay = self.cow_mut().remove(&key);
        // Scoped env: if the key still exists in the parent/base tier, record a
        // tombstone so it stops shadowing through. The visible value before
        // removal is the overlay value if present, else the parent/base value.
        // A capture fallback is a tier below the chain, so it needs the same
        // treatment: without a tombstone, removing a captured name would leave
        // it visible.
        if self.parent.is_some() || self.fallback.is_some() {
            // Chain-aware lookup (covers the base tier at the chain tail and
            // any capture fallback). The overlay entry is already gone, so this
            // is exactly "what would still be visible without a tombstone".
            let parent_val = self.get_sym(key).cloned();
            if parent_val.is_some() {
                let visible = from_overlay.or(parent_val);
                // A tombstone hides the key's lower binding -- possibly a
                // base-tier one -- so it counts as a tier key
                // (`symbol::ever_tier_key`).
                crate::symbol::mark_tier_key(key);
                self.tombstones
                    .get_or_insert_with(Default::default)
                    .insert(key);
                return visible;
            }
        }
        from_overlay
    }

    pub fn get_mut(&mut self, key: &str) -> Option<&mut Value> {
        self.get_mut_sym(Symbol::intern(key))
    }

    pub fn get_mut_sym(&mut self, key: Symbol) -> Option<&mut Value> {
        // Promote a parent-tier or base-only key into the overlay before handing
        // out a mutable reference, so a write to a caller lexical (scoped env) or
        // a built-in constant lands in this frame's overlay and is not silently
        // lost. Common case (overlay hit, or absent) pays nothing extra. A
        // tombstoned key is deleted in this scope, so it is not promoted.
        if !self.inner.contains_key(&key) {
            if self.is_tombstoned(key) {
                return None;
            }
            // Promote from wherever the name is visible — the parent chain,
            // the base tier (`base_get`, at the chain tail), or a capture
            // fallback — so a write to a caller lexical or a captured one lands
            // in this frame's overlay instead of being silently lost. `get_sym`
            // is the single definition of "visible", and re-probing this
            // overlay (a known miss) is one hash on a path that is about to
            // clone a value anyway.
            let promote = self.get_sym(key).cloned();
            if let Some(v) = promote {
                self.untombstone(key);
                // A promotion ADDS a key to this overlay, so it has to reach the
                // code-entry index exactly as an `insert` does.
                self.note_code_entry(key);
                self.cow_mut().insert(key, v);
            }
        }
        // Handing out `&mut` is a write to this key whatever the caller does
        // with it, so it is logged like an `insert` (see `frame_writes`).
        self.note_frame_write(key);
        self.cow_mut().get_mut(&key)
    }

    pub fn retain<F>(&mut self, f: F)
    where
        F: FnMut(&Symbol, &mut Value) -> bool,
    {
        self.materialize_capture();
        self.cow_mut().retain(f);
        // Not loggable key-by-key: drop the frame-write record rather than
        // leave it stale (see `flattened_for_frame`).
        self.frame_writes = None;
        self.refresh_file_sym();
    }

    pub fn iter(&self) -> std::collections::hash_map::Iter<'_, Symbol, Value> {
        self.iter_tier().iter()
    }

    pub fn keys(&self) -> std::collections::hash_map::Keys<'_, Symbol, Value> {
        self.iter_tier().keys()
    }

    /// An upper bound on [`Self::len`] that does not fold a capture fallback
    /// into one map first (a name hidden or shadowed in the capture is counted
    /// once per layer holding it).
    // Cost: O(l), l = layers of the capture fallback.
    pub(crate) fn len_upper_bound(&self) -> usize {
        match &self.fallback {
            Some(fb) if self.parent.is_none() => self.inner.len() + fb.len_upper_bound(),
            _ => self.len(),
        }
    }

    /// The names a closure that ran in this (captured) env may have written,
    /// as a superset of its variables: the keys of the env's own tier and of
    /// the capture's non-shared layers, plus the dynamic variables of the
    /// shared system-name layers. What [`Self::keys`] yields without the
    /// types, constants and `__mutsu_*` metadata of the shared layers, which
    /// no closure body assigns (and without folding the layers into one map).
    // Cost: O(e + l * d), e = own entries, l = layers, d = dynamic keys per shared layer.
    pub(crate) fn written_name_candidates(&self) -> Vec<Symbol> {
        match &self.fallback {
            Some(fb) if self.parent.is_none() => {
                let mut out: Vec<Symbol> = self.inner.keys().copied().collect();
                fb.extend_written_name_candidates(&mut out);
                out
            }
            _ => self.keys().copied().collect(),
        }
    }

    /// The value [`Self::iter`] yields for `key`, if it yields one: a probe of
    /// the same tier, for a caller that visits a few known keys instead of
    /// iterating all of them.
    // Cost: O(1) expected (the folded capture view is built once, as `iter`
    // builds it).
    pub(crate) fn iter_get_sym(&self, key: Symbol) -> Option<&Value> {
        self.iter_tier().get(&key)
    }

    pub fn values(&self) -> std::collections::hash_map::Values<'_, Symbol, Value> {
        self.iter_tier().values()
    }

    pub fn values_mut(&mut self) -> std::collections::hash_map::ValuesMut<'_, Symbol, Value> {
        // Every value in the map is about to be writable and none of the writes
        // names a key: drop the frame-write record (see `flattened_for_frame`).
        self.frame_writes = None;
        self.materialize_capture();
        self.cow_mut().values_mut()
    }

    /// The folded view a layered capture built for iteration, if it exists and
    /// this env is its only holder: it holds a reference of its own to every
    /// value in it, which the GC must count as this env's edges.
    pub(crate) fn gc_capture_merged(&self) -> Option<&Tier> {
        self.capture_merged
            .get()
            .filter(|t| Arc::strong_count(t) == 1)
            .map(|t| &**t)
    }

    /// Drop the folded iteration view (the GC's edge sever).
    pub(crate) fn drop_capture_merged(&mut self) {
        self.capture_merged.take();
    }

    /// [`Self::values_mut`] over this env's own overlay only — the GC's edge
    /// sever, which must not fold (and so copy) a shared capture layer.
    pub(crate) fn overlay_values_mut(
        &mut self,
    ) -> std::collections::hash_map::ValuesMut<'_, Symbol, Value> {
        self.frame_writes = None;
        self.cow_mut().values_mut()
    }

    /// Fold a layered closure capture ([`Self::layered_capture`]) into a
    /// plain flat env, for a mutator that must see every entry as its own
    /// (`retain`, `values_mut`). No-op on any other env.
    // Cost: O(e), e = the capture's entries; O(1) when there is nothing to fold.
    fn materialize_capture(&mut self) {
        if self.parent.is_some() || self.fallback.is_none() {
            return;
        }
        let merged = Arc::clone(self.iter_tier_arc());
        self.inner = merged;
        self.fallback = None;
        self.chain_has_fallback = false;
        self.tombstones = None;
        self.capture_merged = OnceLock::new();
    }

    /// Whether this env's overlay map (`inner`) is uniquely owned by this `Env`
    /// handle — i.e. no other `Env` clone (another closure's capture, a saved
    /// call frame, the live interpreter env) shares the same `Arc<SymMap>`.
    ///
    /// GC edge rule (see `value_gc::uniquely_owned`): a `Trace` impl may claim
    /// the map's contained `Gc` handles as its own edges ONLY when it is the
    /// map's sole holder. The map owns each handle once, so N sharers each
    /// tracing it would report N phantom edge sets and over-decrement live
    /// nodes during trial deletion — a false reclaim that empties live data
    /// (observed: `$*PROGRAM`'s IO::Path attrs wiped in
    /// roast/S11-modules/require.t under `MUTSU_GC=on`).
    #[inline]
    pub(crate) fn gc_overlay_uniquely_owned(&self) -> bool {
        Arc::strong_count(&self.inner) == 1
    }

    /// GC root enumeration (ADR-0001/0002, `docs/gc-level1-detailed-design.md`
    /// §2.2/§11 step 1): visit every `Value` reachable from this env, including
    /// the `parent` overlay chain. Unlike `iter`/`keys`/`values` (overlay-only,
    /// by design — see the `flatten` doc comment above), a GC root scan must see
    /// the whole chain: a scoped child env's parent tier can be the only
    /// reference keeping a container alive.
    ///
    /// Only called from `Interpreter::visit_roots` tests for now (GC Level 1a
    /// step 1); becomes a live production call once the collector (step 4)
    /// lands.
    #[allow(dead_code)]
    pub(crate) fn visit_values(&self, visitor: &mut dyn crate::gc::RootVisitor) {
        for v in self.inner.values() {
            visitor.visit_value(v);
        }
        // The capture fallback is a live tier of this env, reachable by name
        // from the running frame, so it is a root like any other tier.
        if let Some(fb) = &self.fallback {
            for v in fb.all_values() {
                visitor.visit_value(v);
            }
        }
        if let Some(parent) = &self.parent {
            parent.visit_values(visitor);
            return;
        }
        // Chain tail: the per-interpreter base tier's built-in dynamics are
        // roots too (ADR-0086) — they hold the IO handles, `%*ENV` and
        // `$*REPO`. `GLOBAL_BASE` is deliberately not visited: it is a
        // process-lifetime `OnceLock` that is never reclaimed.
        if let Some(base) = &self.dyn_base {
            for v in base.built_values() {
                visitor.visit_value(v);
            }
        }
    }

    /// The per-interpreter base-tier entries this **flat** env still exposes:
    /// the built-in dynamics neither shadowed by its own map nor tombstoned.
    ///
    /// For the consumers that present an env as *the visible environment*
    /// rather than look one name up in it — the `DYNAMIC::` and `PROCESS::`
    /// pseudo-stashes — which would otherwise lose `$*OUT` and friends when
    /// they moved out of the map (ADR-0086 §4).
    pub(crate) fn visible_base_dynamics(&self) -> Vec<(Symbol, Value)> {
        let Some(base) = self.dyn_base() else {
            return Vec::new();
        };
        base.iter()
            .filter(|(k, _)| !self.inner.contains_key(k) && !self.is_tombstoned(**k))
            .map(|(k, v)| (*k, v.clone()))
            .collect()
    }

    /// Full name->value snapshot, merging the immutable base tier under the
    /// overlay (overlay shadows base). Used where a complete view of every
    /// reachable name is required (serialization / cross-context copy), unlike
    /// `iter`/`keys`/`values`, which expose only the mutable overlay.
    pub fn flatten(&self) -> ValueMap {
        // Build the parent view first (the chain tail seeds GLOBAL_BASE), then
        // layer this frame's tombstones and overlay on top.
        let mut out: ValueMap = match &self.parent {
            Some(parent) => parent.flatten(),
            None => match &self.dyn_base {
                Some(base) => base.iter().map(|(k, v)| (k.resolve(), v.clone())).collect(),
                None => global_base()
                    .map(|b| b.iter().map(|(k, v)| (k.resolve(), v.clone())).collect())
                    .unwrap_or_default(),
            },
        };
        // The capture fallback is the lowest tier: `or_insert` so anything the
        // chain (or the base) already provided keeps winning.
        if let Some(fb) = &self.fallback {
            for (k, v) in fb.iter() {
                out.entry(k.resolve()).or_insert_with(|| v.clone());
            }
        }
        if let Some(tomb) = &self.tombstones {
            for k in tomb.iter() {
                out.remove(&k.resolve());
            }
        }
        for (k, v) in self.inner.iter() {
            out.insert(k.resolve(), v.clone());
        }
        out
    }

    /// Every name VISIBLE from this env whose resolved key satisfies `keep`,
    /// walking the parent chain and the immutable base tier the way
    /// [`Self::get`] does — unlike [`Self::keys`], which exposes only this
    /// tier's overlay.
    ///
    /// Key-only, so it costs no `Value` clones: [`Self::flatten`] answers the
    /// same question but deep-copies every value, which is far too expensive
    /// for a per-`EVAL` snapshot.
    /// Every dynamic variable (`$*x`, `@*x`, ...) held by this env's own
    /// tiers — overlays, capture fallbacks and the parent chain, but not the
    /// shared base of built-in dynamics — with its visible value. ADR-0072: an
    /// inline `CATCH` handler reads lexicals through the installing frame's env
    /// but must still see the dynamics the throw site declared.
    // Cost: O(e), e = entries in this env's tiers.
    pub(crate) fn tier_dynamic_entries(&self) -> Vec<(Symbol, Value)> {
        let mut keys: HashSet<Symbol> = HashSet::new();
        let mut cur = self;
        loop {
            keys.extend(cur.inner.dynamic_keys().iter().copied());
            if let Some(fb) = &cur.fallback {
                keys.extend(fb.keys().filter(|k| k.is_dynamic_var_env_key()));
            }
            match &cur.parent {
                Some(parent) => cur = parent,
                None => break,
            }
        }
        keys.into_iter()
            .filter_map(|k| self.get_sym(k).map(|v| (k, v.clone())))
            .collect()
    }

    pub fn visible_keys_where(&self, keep: impl Fn(&str) -> bool + Copy) -> HashSet<String> {
        let mut out: HashSet<String> = match &self.parent {
            Some(parent) => parent.visible_keys_where(keep),
            None => {
                let tier = match self.dyn_base.as_deref() {
                    Some(base) => Some(base),
                    None => global_base(),
                };
                tier.map(|b| {
                    b.keys()
                        .map(|k| k.resolve())
                        .filter(|k| keep(k))
                        .collect::<HashSet<String>>()
                })
                .unwrap_or_default()
            }
        };
        if let Some(fb) = &self.fallback {
            for k in fb.keys() {
                let name = k.resolve();
                if keep(&name) {
                    out.insert(name);
                }
            }
        }
        if let Some(tomb) = &self.tombstones {
            for k in tomb.iter() {
                out.remove(&k.resolve());
            }
        }
        for k in self.inner.keys() {
            let name = k.resolve();
            if keep(&name) {
                out.insert(name);
            }
        }
        out
    }

    pub fn len(&self) -> usize {
        self.iter_tier().len()
    }

    pub fn is_empty(&self) -> bool {
        self.iter_tier().is_empty()
    }

    /// Insert only if key is not present (in overlay or the base tier).
    pub fn entry_or_insert(&mut self, key: String, value: Value) {
        self.entry_or_insert_sym(Symbol::intern(&key), value);
    }

    /// Insert only if key is not present, keyed directly by an interned Symbol.
    /// Avoids the `resolve()` (Symbol -> String) + re-intern round trip that
    /// `entry_or_insert` pays when the caller already holds a Symbol.
    pub fn entry_or_insert_sym(&mut self, key: Symbol, value: Value) {
        if !self.contains_key_sym(key) {
            self.insert_sym(key, value);
        }
    }

    /// [`Self::entry_or_insert_sym`] with the value produced only on a miss.
    ///
    /// The closure-call captured-env merge runs this once per captured entry —
    /// ~45 per call on a body whose creating scope was wide — and the eager
    /// `v.clone()` at the call site paid a GC refcount bump *and* the matching
    /// drop for every entry the caller already had (#7571). The lazy form pays
    /// the clone only where it is actually stored.
    pub fn entry_or_insert_sym_with<F: FnOnce() -> Value>(&mut self, key: Symbol, f: F) {
        if !self.contains_key_sym(key) {
            self.insert_sym(key, f());
        }
    }

    /// Insert only if key is not present (lazy value).
    pub fn entry_or_insert_with<F: FnOnce() -> Value>(&mut self, key: String, f: F) {
        let sym = Symbol::intern(&key);
        if !self.contains_key_sym(sym) {
            self.insert_sym(sym, f());
        }
    }

    /// Direct read access to the inner HashMap (this env's OWN tier only — it
    /// does NOT see the parent chain, unlike `get`/`contains_key_sym`).
    pub(crate) fn inner(&self) -> &SymMap {
        &self.inner
    }
}

impl Default for Env {
    fn default() -> Self {
        Self::new()
    }
}

impl From<ValueMap> for Env {
    fn from(map: ValueMap) -> Self {
        let sym_map: SymMap = map
            .into_iter()
            .map(|(k, v)| (Symbol::intern(&k), v))
            .collect();
        let file_sym = sym_map.get(&file_key()).and_then(file_sym_of);
        Self {
            inner: Arc::new(Tier::new(sym_map)),
            parent: None,
            tombstones: None,
            depth: 0,
            file_sym,
            frame_ids: FrameIds::NONE,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        }
    }
}

impl From<HashMap<Symbol, Value>> for Env {
    fn from(map: HashMap<Symbol, Value>) -> Self {
        let map: SymMap = map.into_iter().collect();
        let file_sym = map.get(&file_key()).and_then(file_sym_of);
        Self {
            inner: Arc::new(Tier::new(map)),
            parent: None,
            tombstones: None,
            depth: 0,
            file_sym,
            frame_ids: FrameIds::NONE,
            frame_root: false,
            fallback: None,
            chain_has_fallback: false,
            chain_has_static_link: false,
            chain_has_routine_owner: false,
            outer_is_unit: false,
            outer_is_foreign_unit: false,
            outer_is_capture: false,
            owns_routine_state: false,
            capture_merged: OnceLock::new(),
            import_tag: 0,
            frame_writes: None,
            code_entries: None,
            dyn_base: None,
        }
    }
}

impl fmt::Debug for Env {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.inner.fmt(f)
    }
}

impl<'a> IntoIterator for &'a Env {
    type Item = (&'a Symbol, &'a Value);
    type IntoIter = std::collections::hash_map::Iter<'a, Symbol, Value>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter_tier().iter()
    }
}

impl IntoIterator for Env {
    type Item = (Symbol, Value);
    type IntoIter = std::collections::hash_map::IntoIter<Symbol, Value>;

    fn into_iter(mut self) -> Self::IntoIter {
        self.materialize_capture();
        Arc::try_unwrap(self.inner)
            .unwrap_or_else(|arc| (*arc).clone())
            .into_map()
            .into_iter()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(name: &str) -> Symbol {
        Symbol::intern(name)
    }

    #[test]
    fn unshadow_clears_a_tombstone_without_an_overlay_value() {
        let key = s("inline_temporary_parent_key");
        let mut parent = Env::new();
        parent.insert_sym(key, Value::int(7));
        let mut frame = Env::scoped_child(parent);
        assert_eq!(frame.remove_sym(key), Some(Value::int(7)));
        assert_eq!(frame.get_sym(key), None);
        frame.unshadow_sym(key);
        assert_eq!(frame.get_sym(key), Some(&Value::int(7)));
    }

    #[test]
    fn fresh_overlay_gets_capacity_and_leaves_the_shared_empty_map_alone() {
        let parent = Env::new();
        let mut a = Env::scoped_child(parent.clone());
        let b = Env::scoped_child(parent);
        a.insert_sym(s("overlay_cap_x"), Value::int(1));
        assert!(a.inner.capacity() >= FRESH_OVERLAY_CAPACITY);
        for (i, k) in ["oc1", "oc2", "oc3", "oc4", "oc5", "oc6"]
            .iter()
            .enumerate()
        {
            a.insert_sym(s(k), Value::int(i as i64));
        }
        assert_eq!(a.inner.len(), 7);
        assert!(
            b.inner.is_empty(),
            "a sibling overlay must not see the writes"
        );
        assert!(
            empty_overlay_ref().is_empty(),
            "the shared empty map stays empty"
        );
        assert_eq!(a.get_sym(s("oc6")).cloned(), Some(Value::int(5)));
    }

    #[test]
    fn plain_user_lexical_classification() {
        // Plain user lexicals (droppable by the closure upvalue capture): a
        // lowercase-identifier scalar (stored sigil-less) or @/%/&-sigiled var.
        for k in ["x", "c", "count", "@arr", "%h", "&helper", "longname"] {
            assert!(
                is_plain_user_lexical(k),
                "{k} should be a plain user lexical"
            );
        }
        // An uppercase initial behind an `@`/`%` sigil is a user variable, not
        // a type name (#19324).
        for k in ["@A000793", "%Cache", "@X1"] {
            assert!(
                is_plain_user_lexical(k),
                "{k} should be a plain user lexical"
            );
        }
        // ...but not a package variable, a pseudo-stash spelling, a sigil-less
        // key (where a type name can stand) or a routine (`&MAIN`) runtime
        // machinery looks up by name.
        for k in [
            "@Math::Sequences::Integer::A000001",
            "%Pkg::Registry",
            "@GLOBAL::Items",
            "@MY::X",
            "@CALLER::X",
            "%OUTER::X",
            "@__mutsu_outer::0:X",
            "&MAIN",
            "X",
        ] {
            assert!(
                !is_plain_user_lexical(k),
                "{k} should be kept (not a plain user lexical)"
            );
        }
        // System names the capture must keep: self, topic/match/error, compile-time
        // `?` vars, dynamic `*` vars, match captures, &?ROUTINE, types, meta.
        for k in [
            "self",
            "_",
            "/",
            "!",
            "?FILE",
            "?LINE",
            "?CLASS",
            "*REPO",
            "@*ARGS",
            "%*ENV",
            "$*HOME",
            "0",
            "1",
            "<name>",
            "&?ROUTINE",
            "&?BLOCK",
            "@_",
            "Cache",
            "Any",
            "__mutsu_type::x",
        ] {
            assert!(
                !is_plain_user_lexical(k),
                "{k} should be kept (not a plain user lexical)"
            );
        }
        // Empty string is not a plain user lexical.
        assert!(!is_plain_user_lexical(""));
    }

    /// Every key the code-entry index must name, and the ones it must not,
    /// derived by brute force from the overlay. The index is allowed to be a
    /// *superset* (removals do not prune it), never a subset.
    fn code_entries_are_a_superset(env: &mut Env) {
        let index = env.code_env_keys();
        let actual: Vec<Symbol> = env
            .inner
            .keys()
            .copied()
            .filter(|k| k.is_code_env_entry())
            .collect();
        for k in &actual {
            assert!(
                index.contains(k),
                "index missed a present code entry: {}",
                k.as_str()
            );
        }
        for k in index.iter() {
            assert!(
                k.is_code_env_entry(),
                "index named a non-code key: {}",
                k.as_str()
            );
        }
    }

    #[test]
    fn code_env_key_classification() {
        for k in [
            "&helper",
            "&?BLOCK",
            "&?ROUTINE",
            "__mutsu_callable_id::M::f",
        ] {
            assert!(s(k).is_code_env_entry(), "{k} is a code env entry");
        }
        for k in ["x", "@arr", "%h", "self", "_", "?FILE", "__mutsu_type::x"] {
            assert!(!s(k).is_code_env_entry(), "{k} is not a code env entry");
        }
    }

    #[test]
    fn code_entry_index_tracks_inserts_and_survives_removals() {
        let mut env = Env::new();
        env.insert("x".into(), Value::int(1));
        env.insert("&f".into(), Value::int(2));
        // First ask materializes the index from the overlay.
        code_entries_are_a_superset(&mut env);
        assert_eq!(env.code_env_keys().len(), 1);
        // A later insert extends the live index rather than invalidating it.
        env.insert("__mutsu_callable_id::MAIN::f".into(), Value::int(3));
        env.insert("&g".into(), Value::int(4));
        code_entries_are_a_superset(&mut env);
        assert_eq!(env.code_env_keys().len(), 3);
        // Re-inserting a known key does not duplicate it.
        env.insert("&g".into(), Value::int(5));
        assert_eq!(env.code_env_keys().len(), 3);
        // A removal may leave a stale entry behind (superset), but every key the
        // index names must still be readable back through the overlay or absent.
        env.remove("&g");
        code_entries_are_a_superset(&mut env);
        assert!(env.overlay_get_sym(s("&g")).is_none());
    }

    /// ADR-12529 phase 1: the per-frame ids are fields every derived env
    /// carries, never names a capture copies or a lookup can find.
    #[test]
    fn frame_ids_ride_along_without_being_names() {
        let mut root = Env::new();
        root.insert("$a".into(), Value::int(1));
        root.set_callable_id(7);
        root.set_block_return(7, 3);
        let mut leaf = scoped_with(root, &[("$b", 2)]);
        assert_eq!(leaf.callable_id(), Some(7));
        assert_eq!(leaf.block_return(), Some((7, 3)));
        leaf.set_callable_id(9);
        let flat = leaf.flattened();
        assert_eq!(flat.callable_id(), Some(9));
        assert_eq!(flat.block_return(), Some((7, 3)));
        let keep = |_: Symbol, _: &Value| true;
        let capture = leaf
            .layered_capture(&keep, &[], None)
            .expect("no tombstones");
        assert_eq!(capture.callable_id(), Some(9));
        assert!(
            flat.iter()
                .chain(capture.iter())
                .all(|(k, _)| !k.as_str().starts_with("__mutsu_")),
            "a frame id leaked into the name map"
        );
    }

    #[test]
    fn code_entry_index_rebuilt_after_a_whole_map_replacement() {
        let mut src: HashMap<Symbol, Value> = HashMap::new();
        src.insert(s("&f"), Value::int(1));
        src.insert(s("y"), Value::int(2));
        // `From<HashMap>` cannot maintain an index, so it must start unindexed
        // and rebuild on the first ask rather than report an empty one.
        let mut env: Env = src.into();
        assert_eq!(env.code_env_keys().len(), 1);
        code_entries_are_a_superset(&mut env);

        // A flatten merges parent tiers into the overlay, which adds code keys
        // this env's index never saw; it must be rebuilt, not carried over.
        let mut root = Env::new();
        root.insert("&outer".into(), Value::int(1));
        let mut leaf = scoped_with(root, &[("z", 3)]);
        assert_eq!(
            leaf.code_env_keys().len(),
            0,
            "overlay-only, parent excluded"
        );
        let mut flat = leaf.flattened();
        assert_eq!(flat.code_env_keys().len(), 1);
        code_entries_are_a_superset(&mut flat);
    }

    #[test]
    fn remove_overlay_sym_does_not_tombstone_the_parent_tier() {
        let mut root = Env::new();
        root.insert("&f".into(), Value::int(1));
        let mut leaf = scoped_with(root, &[]);
        leaf.insert("&f".into(), Value::int(2));
        assert_eq!(leaf.get_sym(s("&f")), Some(&Value::int(2)));
        // Undoing this tier's write must let the parent's binding shadow back
        // through -- unlike `remove_sym`, which would tombstone the name.
        leaf.remove_overlay_sym(s("&f"));
        assert_eq!(leaf.get_sym(s("&f")), Some(&Value::int(1)));
    }

    fn scoped_with(parent: Env, writes: &[(&str, i64)]) -> Env {
        let mut e = Env::scoped_child(parent);
        for (k, v) in writes {
            e.insert(k.to_string(), Value::int(*v));
        }
        e
    }

    #[test]
    fn chain_lookup_reads_through_all_tiers() {
        let mut root = Env::new();
        root.insert("a".into(), Value::int(1));
        let mid = scoped_with(root, &[("b", 2)]);
        let leaf = scoped_with(mid, &[("c", 3)]);
        // Each tier's key is visible from the leaf.
        assert_eq!(leaf.get_sym(s("a")), Some(&Value::int(1)));
        assert_eq!(leaf.get_sym(s("b")), Some(&Value::int(2)));
        assert_eq!(leaf.get_sym(s("c")), Some(&Value::int(3)));
        assert!(leaf.get_sym(s("missing")).is_none());
        assert!(leaf.contains_key_sym(s("a")));
        assert!(!leaf.contains_key_sym(s("missing")));
    }

    /// Build the tier a closure capture would install (ADR-0092).
    fn capture_of(writes: &[(&str, i64)]) -> std::sync::Arc<CaptureView> {
        let mut e = Env::new();
        for (k, v) in writes {
            e.insert((*k).to_string(), Value::int(*v));
        }
        e.capture_view()
    }

    #[test]
    fn a_capture_fallback_is_the_lowest_tier_of_the_chain() {
        let mut root = Env::new();
        root.insert("shared".into(), Value::int(1));
        let mut frame = scoped_with(root, &[("own", 2)]);
        frame.set_capture_fallback(capture_of(&[("shared", 99), ("captured", 3)]));

        // The chain wins over the capture -- that is the `entry_or_insert_sym_with`
        // don't-overwrite default the tier replaces.
        assert_eq!(frame.get_sym(s("shared")), Some(&Value::int(1)));
        // A name the chain does not provide comes from the capture.
        assert_eq!(frame.get_sym(s("captured")), Some(&Value::int(3)));
        assert!(frame.contains_key_sym(s("captured")));
        assert!(!frame.contains_key_sym(s("missing")));
        // Iteration stays overlay-only, so the exit writeback does not see a
        // captured name the body never touched.
        assert_eq!(frame.keys().copied().collect::<Vec<_>>(), vec![s("own")]);
    }

    #[test]
    fn a_closure_frame_marked_outer_is_capture_reads_its_capture_before_callers() {
        let mut program = Env::new();
        program.insert("ps".into(), Value::int(10));
        // The caller: a routine frame whose block binds `x` and `later`.
        let caller = scoped_with(Env::scoped_child(program), &[("x", 1), ("later", 5)]);
        let mut frame = Env::scoped_child(caller);
        frame.set_capture_fallback(capture_of(&[("x", 2)]));
        // Unmarked, the caller's block wins over the capture.
        assert_eq!(frame.get_sym(s("x")), Some(&Value::int(1)));
        frame.mark_outer_is_capture();
        // Marked: the capture, then the program scope, before any caller.
        assert_eq!(frame.get_sym(s("x")), Some(&Value::int(2)));
        assert_eq!(frame.get_sym(s("ps")), Some(&Value::int(10)));
        // A name neither binds is not the closure's: its callers' lexicals
        // are a dynamic scope, not its outer (#18248).
        assert_eq!(frame.get_sym(s("later")), None);
    }

    #[test]
    fn a_callee_chained_over_a_closure_frame_still_sees_its_capture() {
        let mut frame = Env::scoped_child(Env::new());
        frame.set_capture_fallback(capture_of(&[("captured", 3)]));
        let callee = scoped_with(frame, &[("local", 4)]);
        // The merge used to leave captured names in the closure's overlay, which
        // a callee resolves through its parent chain. The fallback pass has to
        // consult every tier's fallback, not just the leaf's, to keep that.
        assert_eq!(callee.get_sym(s("captured")), Some(&Value::int(3)));
    }

    #[test]
    fn the_tail_most_capture_wins_between_nested_closures() {
        let mut outer = Env::scoped_child(Env::new());
        outer.set_capture_fallback(capture_of(&[("x", 1)]));
        let mut inner = Env::scoped_child(outer);
        inner.set_capture_fallback(capture_of(&[("x", 2)]));
        // The outer closure's frame is the inner one's enclosing lexical scope.
        assert_eq!(inner.get_sym(s("x")), Some(&Value::int(1)));
        // Flattening must reproduce the tiered answer exactly.
        assert_eq!(inner.flattened().get_sym(s("x")), Some(&Value::int(1)));
    }

    #[test]
    fn a_write_shadows_the_capture_and_a_remove_tombstones_it() {
        let mut frame = Env::scoped_child(Env::new());
        frame.set_capture_fallback(capture_of(&[("captured", 3)]));
        // `get_mut` promotes a captured name into the overlay, or the write
        // would land nowhere.
        *frame.get_mut("captured").expect("promoted") = Value::int(7);
        assert_eq!(frame.get_sym(s("captured")), Some(&Value::int(7)));
        // A removal has to tombstone: the capture is a tier below, so dropping
        // the overlay entry alone would make the captured value reappear.
        assert_eq!(frame.remove("captured"), Some(Value::int(7)));
        assert!(frame.get_sym(s("captured")).is_none());
        assert!(!frame.contains_key_sym(s("captured")));
    }

    #[test]
    fn flattening_folds_the_capture_in_under_the_chain() {
        let mut root = Env::new();
        root.insert("shared".into(), Value::int(1));
        let mut frame = scoped_with(root, &[("own", 2)]);
        frame.set_capture_fallback(capture_of(&[("shared", 99), ("captured", 3)]));
        let flat = frame.flattened();
        assert!(!flat.is_scoped());
        assert_eq!(flat.get_sym(s("shared")), Some(&Value::int(1)));
        assert_eq!(flat.get_sym(s("own")), Some(&Value::int(2)));
        assert_eq!(flat.get_sym(s("captured")), Some(&Value::int(3)));
    }

    #[test]
    fn capture_tier_of_a_closure_frame_carries_its_own_capture() {
        // A `Sub` built straight from a live closure frame (`whenever`) keeps
        // that frame's capture in a fallback, not its overlay, so the tier the
        // next call installs has to be the union of the two.
        let mut frame = Env::scoped_child(Env::new());
        frame.insert("own".into(), Value::int(2));
        frame.set_capture_fallback(capture_of(&[("own", 99), ("outer", 1)]));
        let tier = frame.capture_view();
        assert_eq!(tier.get(&s("outer")), Some(&Value::int(1)));
        // The overlay shadows the fallback within the merged view.
        assert_eq!(tier.get(&s("own")), Some(&Value::int(2)));
    }

    #[test]
    fn a_frame_carrying_a_capture_is_never_skipped_as_an_empty_tier() {
        // `scoped_child`'s empty-tier reuse treats a write-free overlay as
        // invisible. A fallback makes the tier visible even so; skipping it
        // would drop the capture from the chain entirely.
        let mut frame = Env::scoped_child(Env::new());
        frame.set_capture_fallback(capture_of(&[("captured", 3)]));
        assert!(frame.overlay_is_shared_empty());
        let child = Env::scoped_child(frame);
        assert_eq!(child.get_sym(s("captured")), Some(&Value::int(3)));
    }

    #[test]
    fn overlay_shadows_parent() {
        let mut root = Env::new();
        root.insert("x".into(), Value::int(1));
        let leaf = scoped_with(root, &[("x", 99)]);
        assert_eq!(leaf.get_sym(s("x")), Some(&Value::int(99)));
    }

    #[test]
    fn iter_is_overlay_only() {
        let mut root = Env::new();
        root.insert("a".into(), Value::int(1));
        let leaf = scoped_with(root, &[("b", 2)]);
        let keys: Vec<String> = leaf.iter().map(|(k, _)| k.resolve()).collect();
        // Only the leaf's own write, not the parent's `a`.
        assert_eq!(keys, vec!["b".to_string()]);
    }

    #[test]
    fn tombstone_hides_parent_key_through_chain() {
        let mut root = Env::new();
        root.insert("a".into(), Value::int(1));
        let mut leaf = Env::scoped_child(root);
        let removed = leaf.remove("a");
        assert_eq!(removed, Some(Value::int(1)));
        // Hidden in this scope, but not deleted from the parent tier.
        assert!(leaf.get_sym(s("a")).is_none());
        assert!(!leaf.contains_key_sym(s("a")));
        // Re-inserting clears the tombstone.
        leaf.insert("a".into(), Value::int(5));
        assert_eq!(leaf.get_sym(s("a")), Some(&Value::int(5)));
    }

    #[test]
    fn flattened_preserves_full_view_and_tombstones() {
        let mut root = Env::new();
        root.insert("a".into(), Value::int(1));
        root.insert("gone".into(), Value::int(7));
        let mid = scoped_with(root, &[("b", 2)]);
        let mut leaf = mid;
        leaf.insert("c".into(), Value::int(3));
        leaf.remove("gone");
        let flat = leaf.flattened();
        assert!(!flat.is_scoped());
        assert_eq!(flat.depth, 0);
        assert_eq!(flat.get_sym(s("a")), Some(&Value::int(1)));
        assert_eq!(flat.get_sym(s("b")), Some(&Value::int(2)));
        assert_eq!(flat.get_sym(s("c")), Some(&Value::int(3)));
        assert!(flat.get_sym(s("gone")).is_none());
    }

    #[test]
    fn empty_tiers_are_reused_not_stacked() {
        // A scoped parent whose overlay never received a write is invisible to
        // lookups; scoped_child must chain over its parent instead of stacking
        // (pure recursion then runs at constant depth — no flatten churn).
        let mut root = Env::new();
        root.insert("root".into(), Value::int(42));
        let mut env = Env::scoped_child(root);
        for _ in 0..(MAX_OVERLAY_DEPTH as usize * 4) {
            env = Env::scoped_child(env);
            assert_eq!(env.depth, 1, "empty tiers must not grow the chain");
        }
        assert_eq!(env.get_sym(s("root")), Some(&Value::int(42)));
        // A written tier is NOT skipped: its entry stays visible in the child.
        let written = scoped_with(env, &[("b", 2)]);
        let child = Env::scoped_child(written);
        assert_eq!(child.depth, 2);
        assert_eq!(child.get_sym(s("b")), Some(&Value::int(2)));
        // A tombstoned (remove-only) tier is NOT skipped either.
        let mut root2 = Env::new();
        root2.insert("a".into(), Value::int(1));
        let mut tomb = Env::scoped_child(root2);
        tomb.remove("a");
        let child2 = Env::scoped_child(tomb);
        assert_eq!(child2.depth, 2);
        assert!(child2.get_sym(s("a")).is_none());
    }

    #[test]
    fn filtered_flat_outermost_tier_rejections_do_not_leak() {
        // The outermost tier is walked into a still-empty `out`, so its rejected
        // keys take the no-remove fast path (#7565): a rejection there cannot be
        // suppressing an outer tier's kept entry, because there is no outer
        // tier. Pin that the result is exactly what a remove-on-every-rejection
        // walk gives -- a rejected key absent either way, and a nearer tier's
        // kept entry of a name the outermost tier rejected still present.
        let mut root = Env::new();
        root.insert("keep".into(), Value::int(1));
        root.insert("outer-drop".into(), Value::int(2));
        root.insert("shadowed".into(), Value::int(3));
        let mut leaf = Env::scoped_child(root);
        leaf.insert("shadowed".into(), Value::int(4));
        leaf.insert("leaf-drop".into(), Value::int(5));

        let merged = leaf
            .filtered_flat(&|k, _v| k.with_str(|name| name != "outer-drop" && name != "leaf-drop"));
        assert_eq!(merged.get_sym(s("keep")), Some(&Value::int(1)));
        assert!(
            merged.get_sym(s("outer-drop")).is_none(),
            "a key the outermost tier rejects must not survive"
        );
        assert!(
            merged.get_sym(s("leaf-drop")).is_none(),
            "a key a nearer tier rejects must not survive"
        );
        assert_eq!(
            merged.get_sym(s("shadowed")),
            Some(&Value::int(4)),
            "the nearer tier's entry must still shadow the outermost one"
        );
    }

    #[test]
    fn filtered_flat_chain_walk_respects_tombstones_and_shadowing() {
        // `filtered_flat` is the chain-aware enumeration primitive ADR-0035
        // Mechanism 1 relies on: a whole-env walk must see exactly the same
        // entries `Env::get()` would for every key -- outermost tier first,
        // nearer tiers overwriting, tombstoned keys suppressed. This is what
        // `dynamic_pseudo_stash_entries` uses (instead of `iter()`, which is
        // top-overlay-only) to enumerate `PROCESS::`/`DYNAMIC::` dynamics
        // through the whole overlay-parent chain of every stacked caller env.
        let mut root = Env::new();
        root.insert("a".into(), Value::int(1));
        root.insert("shadowed".into(), Value::int(100));
        let mut mid = Env::scoped_child(root);
        mid.insert("shadowed".into(), Value::int(2)); // shadows root's entry
        mid.insert("b".into(), Value::int(3));
        let mut leaf = Env::scoped_child(mid);
        leaf.remove("a"); // tombstoned: must not survive into the merged view
        leaf.insert("c".into(), Value::int(4));

        let merged = leaf.filtered_flat(&|_, _| true);
        assert!(!merged.is_scoped());
        assert!(
            merged.get_sym(s("a")).is_none(),
            "tombstoned key must be suppressed"
        );
        assert_eq!(
            merged.get_sym(s("shadowed")),
            Some(&Value::int(2)),
            "nearer tier must shadow the outer one"
        );
        assert_eq!(merged.get_sym(s("b")), Some(&Value::int(3)));
        assert_eq!(merged.get_sym(s("c")), Some(&Value::int(4)));
        // The merged view agrees with per-key `get_sym` on the source chain
        // for every key -- the coherence property the helper exists for.
        for key in ["a", "b", "c", "shadowed", "missing"] {
            assert_eq!(
                merged.get_sym(s(key)),
                leaf.get_sym(s(key)),
                "filtered_flat must agree with get_sym for {key:?}"
            );
        }
    }

    #[test]
    fn depth_is_bounded_under_deep_nesting() {
        // Chaining far past MAX_OVERLAY_DEPTH must keep the chain length bounded
        // (scoped_child flattens the parent at the limit) while still reading the
        // deepest lexical correctly.
        let mut env = Env::new();
        env.insert("root".into(), Value::int(42));
        for i in 0..(MAX_OVERLAY_DEPTH as i64 * 4) {
            env = scoped_with(env, &[("tmp", i)]);
            assert!(
                env.depth <= MAX_OVERLAY_DEPTH,
                "depth {} exceeded bound {}",
                env.depth,
                MAX_OVERLAY_DEPTH
            );
        }
        // The original root lexical is still reachable through the flattened tiers.
        assert_eq!(env.get_sym(s("root")), Some(&Value::int(42)));
    }

    #[test]
    fn flattened_for_frame_carries_the_tier_writes_as_a_log() {
        // The collapse is what the light-call unwind loses its footing on: after
        // it, "the overlay" and "the whole visible scope" are one map. The log is
        // what keeps the frame's own writes distinguishable (#7630).
        let mut caller = Env::new();
        caller.insert("caller-lex".into(), Value::int(1));
        let leaf = scoped_with(caller, &[("mine", 2)]);
        assert!(
            leaf.frame_writes().is_none(),
            "a scoped tier IS its own log"
        );

        let flat = leaf.flattened_for_frame();
        assert!(!flat.is_scoped(), "the guard needs a flat env");
        assert_eq!(flat.get_sym(s("caller-lex")), Some(&Value::int(1)));
        assert_eq!(flat.frame_writes(), Some(&[s("mine")][..]));
    }

    #[test]
    fn a_write_after_the_flatten_is_logged_too() {
        let mut caller = Env::new();
        caller.insert("caller-lex".into(), Value::int(1));
        let mut flat = scoped_with(caller, &[("before", 2)]).flattened_for_frame();
        flat.insert("after".into(), Value::int(3));
        flat.remove("gone");

        let logged: Vec<String> = flat
            .frame_writes()
            .expect("still recording")
            .iter()
            .map(|k| k.resolve())
            .collect();
        assert!(logged.contains(&"before".to_string()));
        assert!(logged.contains(&"after".to_string()));
        // `remove` of an absent key on a flat env is a no-op, so it is not a write.
        assert!(!logged.contains(&"gone".to_string()));
        // The caller lexical the flatten swept in is NOT this frame's write.
        assert!(!logged.contains(&"caller-lex".to_string()));
    }

    #[test]
    fn retain_frame_writes_drops_only_the_frames_own_names() {
        let mut caller = Env::new();
        caller.insert("caller-lex".into(), Value::int(1));
        caller.insert("?FILE".into(), Value::str("outer.raku".to_string()));
        let mut flat = scoped_with(caller, &[("mine", 2), ("escapes", 3)]).flattened_for_frame();

        let ran = flat.retain_frame_writes(|k| k != crate::sym!("mine"));
        assert!(ran, "a flattened frame env reports its log");
        // The frame's own local is gone; its captured-outer write stays, and so
        // does everything the flatten merely swept in from the caller.
        assert!(flat.get_sym(s("mine")).is_none());
        assert_eq!(flat.get_sym(s("escapes")), Some(&Value::int(3)));
        assert_eq!(flat.get_sym(s("caller-lex")), Some(&Value::int(1)));
        assert_eq!(flat.source_file_sym(), Some(s("outer.raku")));
        // The kept name is still logged for the enclosing frame.
        assert_eq!(flat.frame_writes(), Some(&[s("escapes")][..]));
        // An env that never carried a log says so, and is left alone.
        let mut plain = scoped_with(Env::new(), &[("x", 1)]);
        assert!(!plain.retain_frame_writes(|_| false));
        assert_eq!(plain.get_sym(s("x")), Some(&Value::int(1)));
    }

    #[test]
    fn repeated_writes_to_one_name_do_not_grow_the_log() {
        // #8489: the log is a set of names. A frame rewriting the same few
        // lexicals once per iteration must not append once per write.
        let mut caller = Env::new();
        caller.insert("caller-lex".into(), Value::int(1));
        let mut flat = scoped_with(caller, &[("mine", 0)]).flattened_for_frame();
        let before = flat.frame_writes().expect("recording").len();
        for i in 0..1000 {
            flat.insert("mine".into(), Value::int(i));
            flat.insert("other".into(), Value::int(i));
        }
        let writes = flat.frame_writes().expect("still recording");
        assert_eq!(writes.len(), before + 1, "only `other` is new");
        let mut sorted: Vec<_> = writes.to_vec();
        sorted.sort_by_key(|k| k.resolve());
        sorted.dedup();
        assert_eq!(sorted.len(), writes.len(), "each key appears at most once");
    }

    #[test]
    fn rewriting_a_logged_name_does_not_copy_a_log_shared_with_a_saved_caller_env() {
        // #8489: `push_call_frame` clones the env (sharing the log's `Arc`) once
        // per nested call. A write to an already-logged name must stay
        // read-only, or the first one after each share deep-copies the whole
        // log -- O(log length) per call, O(n^2) over the frame's lifetime. A
        // copy shows up as the log moving to a new address.
        let mut caller = Env::new();
        for i in 0..64 {
            caller.insert(format!("lex{i}"), Value::int(i));
        }
        let names: Vec<(String, i64)> = (0..64).map(|i| (format!("w{i}"), i)).collect();
        let refs: Vec<(&str, i64)> = names.iter().map(|(n, v)| (n.as_str(), *v)).collect();
        let mut flat = scoped_with(caller, &refs).flattened_for_frame();
        for _ in 0..100 {
            let saved = flat.clone();
            let addr = flat.frame_writes().expect("recording").as_ptr();
            flat.insert("w7".into(), Value::int(9));
            assert_eq!(
                flat.frame_writes().expect("recording").as_ptr(),
                addr,
                "a write to an already-logged name copied the shared log"
            );
            assert_eq!(saved.frame_writes().expect("recording").as_ptr(), addr);
        }
    }

    #[test]
    fn a_bulk_overlay_edit_drops_the_log_rather_than_leaving_it_stale() {
        let mut caller = Env::new();
        caller.insert("caller-lex".into(), Value::int(1));
        let mut flat = scoped_with(caller, &[("mine", 2)]).flattened_for_frame();
        assert!(flat.frame_writes().is_some());
        flat.retain(|_, _| true);
        assert!(
            flat.frame_writes().is_none(),
            "a retain cannot be logged key-by-key, so the log must go"
        );
    }
}
