//! Classifiers of env-key spellings: pure functions of a name's string, with
//! no environment behind them. They live below `env` so the parser and the AST
//! can use them without naming the runtime's environment (ADR-21905 slice 2);
//! `crate::env` re-exports every one, so its callers keep their paths.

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
pub const LEX_SELF: &str = "$self";

/// Internal assignment target emitted for `self = ...` inside a method.
///
/// A method's implicit invocant is normally immutable, but an aggregate
/// invocant such as `@items` is a caller-owned container and Raku lets a
/// method replace that container through `self`.  Keeping this marker out of
/// the user namespace lets the ordinary assignment machinery perform the
/// write-through without making plain object/scalar invocants mutable.
pub const IMPLICIT_SELF_ASSIGN_NAME: &str = "__mutsu_implicit_self_assign";

/// Render a scalar variable's env/AST name with its `$` sigil, without doubling
/// the sigil [`LEX_SELF`] already carries.
pub fn sigiled_scalar_name(name: &str) -> String {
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
/// (`crate::runtime::Interpreter::capture_closure_env`, single-store Slice E)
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
pub fn is_plain_user_lexical(name: &str) -> bool {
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

/// [`is_plain_user_lexical`], a scalar with a capitalized name (`$EPS`), or
/// the `@_` a routine declares: a class in the routine reads them all as
/// variables of the scope around it. Only for names known to be variables:
/// the key of `$F` is that of a type `F`. A term key (`\F`) is refused as
/// [`is_plain_user_lexical`] refuses it.
// Cost: that of `is_plain_user_lexical`.
pub fn is_declaring_scope_lexical(name: &str) -> bool {
    name == "@_"
        || is_plain_user_lexical(name)
        || (name.starts_with(|c: char| c.is_ascii_uppercase())
            && !crate::qualified::has_separator(name))
}

/// True for a plain code lexical's env key: `&` followed by an ASCII
/// identifier (`&c`, `&build-it`, `&Foo`). Excludes everything that carries an
/// alias in the env besides its own key: a twigil (`&*dyn`, `&!x`, `&.x`,
/// `&?ROUTINE`), a package qualifier (`&Foo::bar`) and an operator or term
/// category (`&infix:<+>`, `&term:<x>`). A non-ASCII identifier answers
/// `false`, which only means the caller takes its general path.
// Cost: O(n), n = the name's length.
pub fn is_plain_code_lexical_name(name: &str) -> bool {
    let Some(rest) = name.strip_prefix('&') else {
        return false;
    };
    let b = rest.as_bytes();
    b.first().is_some_and(|c| c.is_ascii_alphabetic())
        && b.iter()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'_' | b'-' | b'\''))
}

/// User lexical names that a selected EVAL context may carry. An uppercase
/// initial can name a scalar, array, hash or code lexical as well as a type;
/// all of them belong to the selected static scope. Qualified names are
/// package bindings and retain their ordinary package resolution.
#[inline]
pub fn is_eval_context_lexical(name: &str) -> bool {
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
pub fn is_user_lexical_or_term_key(name: &str) -> bool {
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
pub fn is_user_variable_key(name: &str) -> bool {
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
pub fn is_attr_twigil_env_key(name: &str) -> bool {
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
/// `crate::runtime::Interpreter::resolve_bare_type_name`). The topic `$_` is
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
pub fn is_magic_sigilless_key(name: &str) -> bool {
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
pub fn is_dynamic_var_name(name: &str) -> bool {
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
pub fn is_dynamic_var_env_key(key: &str) -> bool {
    key.trim_start_matches(['$', '@', '%', '&'])
        .starts_with('*')
}

/// `crate::env::static_link::lexically_scoped` on the name's string, which decides it: the symbol
/// flag word memoizes the answer ([`crate::symbol::flags::LEXICALLY_SCOPED`]).
// Cost: O(|name|).
pub fn lexically_scoped_name(s: &str) -> bool {
    let upper_ident = |name: &str| {
        name.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
            && name
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
    };
    is_plain_user_lexical(s)
        || is_attr_twigil_env_key(s)
        || s.strip_prefix(crate::symbol::TYPE_META_PREFIX)
            .is_some_and(is_plain_user_lexical)
        // What a caller's `$x` is bound to says nothing about the running
        // code's own `$x` (#25620).
        || s.strip_prefix(crate::symbol::SIGILLESS_ALIAS_KEY_PREFIX)
            .is_some_and(is_plain_user_lexical)
        || upper_ident(s)
        || s.starts_with(crate::meta_ns::MetaNs::ModuleMerge.prefix())
        // A sigil-less term (`my constant SECRET`, `my \Thing`) is a lexical
        // like any other; the lowercase spelling is a plain user lexical
        // already, the uppercase-initial one is not.
        || s.strip_prefix(crate::term_names::TERM_PREFIX).is_some_and(upper_ident)
        // An enum key read by its bare spelling (`my enum Col <Red>`).
        || s.starts_with(crate::meta_ns::ENUM_BARE_PREFIX)
}
