//! The shape of a parameter's binding, decided from its declaration alone:
//! how a `$` parameter holds the value bound to it ([`ScalarParamBind`]) and
//! which closure signatures the light bind may serve ([`light_def_params`]).
//! Both are settled once per routine, when its code is built, so they live
//! below `Value` and the bytecode, which carry the answers (#10779). The
//! binding itself is the VM's (`vm_scalar_param_bind`,
//! `vm_closure_light_def_bind`).

use crate::ast::{ParamDef, ReadonlyKind};
use crate::symbol::Symbol;

/// What binding a parameter does to the incoming value's itemization.
#[derive(Clone, Copy, Debug, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum ScalarParamBind {
    /// A plain `$` parameter: the value is put in a (read-only) Scalar, so an
    /// Array/List/Hash argument is ONE item in list context.
    Itemize,
    /// [`Self::Itemize`] for a parameter the body applies `does` to
    /// (ADR-14144): the argument's own container stays, because the composed
    /// value goes back into it.
    ItemizeInPlace,
    /// Bound as passed: `@`/`%`/`&`, sigilless, `is raw` / `is rw`, invocants.
    Keep,
    /// A `$` parameter whose nominal type cannot be Iterable-related
    /// (`Positional $x`): the argument is decontainerized, so even an
    /// itemized `$[1, 2]` flattens.
    Decont,
    /// A `$` parameter whose nominal type is a user class, role or subset:
    /// whether it relates to `Iterable` is the type registry's answer, so
    /// the binder resolves it to [`Self::Itemize`] or [`Self::Decont`]
    /// (`Interpreter::resolve_param_bind`, #20151). Where nothing resolves
    /// it (the compiler's `@a = $x`), it is `Itemize`.
    Nominal,
    /// An untyped `$x is copy`: a Scalar of its own the argument is assigned
    /// to, so `Nil` leaves the default in it, and anything else is
    /// [`Self::Itemize`]d.
    Copy,
}

/// The [`ScalarParamBind`] of a parameter declaration.
///
/// Depends only on the declaration -- its sigil, traits, name and nominal
/// type -- never on the argument.
// Cost: O(t + len(tc)), t = the parameter's trait count, tc = its type
// constraint's spelling.
pub fn scalar_param_bind(pd: &ParamDef) -> ScalarParamBind {
    let has_trait = |name: &str| pd.traits.iter().any(|t| t == name);
    if pd.sigilless
        || pd.is_invocant
        || pd.name.starts_with(['@', '%', '&'])
        || has_trait("raw")
        || has_trait("rw")
        // The name half of `itemize_scalar_store`'s own guard, folded in so
        // the precomputed mode answers the whole question. A `$_` that is
        // written in a signature is a parameter as any other, not the topic
        // that aliases its source (#24172).
        || (pd.name != "_" && name_is_itemize_exempt(&pd.name))
    {
        return ScalarParamBind::Keep;
    }
    if has_trait("copy") {
        return match pd.type_constraint.as_deref() {
            None | Some("Any") => ScalarParamBind::Copy,
            Some(_) => ScalarParamBind::Itemize,
        };
    }
    if pd.is_does_target() {
        return ScalarParamBind::ItemizeInPlace;
    }
    match pd
        .type_constraint
        .as_deref()
        .map(nominal_type_skips_item_wrap)
    {
        Some(Some(true)) => ScalarParamBind::Decont,
        Some(None) => ScalarParamBind::Nominal,
        Some(Some(false)) | None => ScalarParamBind::Itemize,
    }
}

/// True when a name is exempt from scalar-store itemization: the topic, a
/// `&`-sigiled Callable binding, and the internal `__mutsu*` keys. Purely a
/// property of the name, so a caller binding the same name repeatedly (a
/// routine parameter, on every call) can settle it once.
// Cost: O(1).
#[inline]
pub fn name_is_itemize_exempt(name: &str) -> bool {
    name == "_" || name.starts_with('&') || name.starts_with("__mutsu")
}

/// The nominal type a constraint names: `Positional:D`, `Positional[Int]` and
/// `Positional(Any)` (a coercion whose nominal target is `Positional`) all
/// reduce to `Positional`; a qualified `Foo::Bar` stays whole.
// Cost: O(len(tc)).
#[inline]
pub fn nominal_base(tc: &str) -> &str {
    let base = tc.split(['(', '[']).next().unwrap_or(tc);
    crate::type_smiley::strip_type_smiley(base)
}

/// Does a `$` parameter whose nominal type is `tc` bind WITHOUT the read-only
/// Scalar wrapper? `None` for a type only the registry can answer for.
///
/// Rakudo's binder wraps a plain `$` parameter only when its nominal type
/// relates to `Iterable` either way (`nqp::istype($nomtype, Iterable) ||
/// nqp::istype(Iterable, $nomtype)`). Otherwise the value "can't flatten" and
/// is bound as itself, so `.VAR` of an `Int $a` is the `Int` (#20128):
///
/// - `Mu`, `Any` and `Cool` (which `Iterable` is) and `Iterable` itself wrap;
/// - a builtin type wraps exactly when it composes `Iterable` (`List`, `Hash`,
///   `Seq`, `Range`, ...), per the raku-adjudicated type catalog;
/// - any other builtin type (`Int`, `Str`, `Pair`, `Set`, `Junction`, ...)
///   and a builtin role (`Numeric`, `Callable`, `Positional`, ...) does not.
///
/// A name the catalog does not know -- a user class or role, a subset --
/// is `None`: whether it composes `Iterable` is in the type registry, which
/// this declaration-only predicate (precomputed per routine) does not have.
/// The binder resolves it (`Interpreter::resolve_param_bind`, #20151).
// Cost: O(len(tc)) expected (one probe of a per-thread memo); a first ask is
// O(len(tc)) plus O(m) for a catalog type, m = its MRO length.
pub fn nominal_type_skips_item_wrap(tc: &str) -> Option<bool> {
    // The answer reads only the spelling and the static catalog, and the
    // general binder asks it for every typed parameter on every call (a
    // catalog MRO walk, ~1k instructions): remember it per spelling.
    thread_local! {
        static MEMO: std::cell::RefCell<rustc_hash::FxHashMap<Box<str>, Option<bool>>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    if let Some(hit) = MEMO.with(|memo| memo.borrow().get(tc).copied()) {
        return hit;
    }
    let answer = nominal_type_skips_item_wrap_uncached(tc);
    MEMO.with(|memo| {
        let mut memo = memo.borrow_mut();
        // Spellings are source text, so the table is bounded by the program;
        // a generated-type flood starts it over instead of growing it.
        if memo.len() >= 4096 {
            memo.clear();
        }
        memo.insert(tc.into(), answer);
    });
    answer
}

// Cost: O(len(tc)) plus O(m) for a catalog type, m = its MRO length.
fn nominal_type_skips_item_wrap_uncached(tc: &str) -> Option<bool> {
    // The parser pins a core type's name with `CORE::` where a `my` type of
    // the program has it too.
    let base = nominal_base(tc.strip_prefix("CORE::").unwrap_or(tc));
    // A sized buffer alias (`buf8`, `blob16`, ...) names its parameterized
    // type (`Buf[uint8]`), which is the catalog's key (#20199).
    // `utf8`/`utf16` are catalog rows of their own, so the catalog answers first.
    let base = match crate::known_types::buf_type_alias(base) {
        Some(canonical) if crate::builtin_types::catalog::builtin_type_info(base).is_none() => {
            canonical
        }
        _ => base,
    };
    match base {
        "Mu" | "Any" | "Cool" | "Iterable" => Some(false),
        _ if crate::builtin_types::catalog::builtin_type_info(base).is_some() => Some(
            !crate::builtin_types::catalog::builtin_type_has_role(base, "Iterable"),
        ),
        _ if crate::builtin_types::catalog::is_catalog_role(base) => Some(true),
        _ => None,
    }
}

/// One parameter of a signature [`light_def_params`] accepted, with the
/// answers the general binder derives from its `ParamDef` on every call.
#[derive(Debug)]
pub struct LightDefParam {
    /// `ParamDef::name`, interned.
    sym: Symbol,
    /// What binding does to the value's itemization: `Itemize` for a plain
    /// `$x`, `Keep` for `$x is raw` (and an itemization-exempt name).
    bind: ScalarParamBind,
    /// The mark the general binder's readonly pass leaves on the parameter.
    /// A plain `$x` is a readonly alias; an `is raw` one bound to a value with
    /// no caller container behind it (the only kind
    /// `Interpreter::closure_light_def_bind` accepts) is an immutable value.
    readonly: ReadonlyKind,
    /// Declared `Mu $x`: the type admits every value and never autothreads,
    /// so the only thing the general binder does for it beyond an untyped
    /// parameter is record the `Mu` container constraint.
    mu_typed: bool,
    /// Declared with a core scalar type (`Str $x`, `Int:D $x`, `Real $x`): the
    /// light binds take only an argument that is exactly a plain value of
    /// that type (`CoreNominal::admits`), which the general binder's type
    /// check would pass unchanged; anything else (a subclass, an allomorph,
    /// a `Bool` for `Int`, a type object) declines to the general binder.
    nominal: Option<CoreNominal>,
    /// An untyped routine parameter: the general binder checks its argument
    /// against the implicit `Any`. A block parameter defaults to `Mu` and is
    /// not checked, as is a declared `Mu $x`.
    implicit_any: bool,
    /// The sigil of a plain `@x` or `%x`, which binds the argument's own
    /// container ([`light_call_params`]).
    aggregate: Option<char>,
    /// `$x is copy`: a variable of the call's own, which the body may store
    /// into ([`light_call_params`]).
    copy: bool,
    /// The type a `$x` names when it is no core one (`P $x`, `P:D $x`),
    /// without the smiley. The parameter type cache answers for the argument
    /// ([`light_call_params`]).
    user_type: Option<Symbol>,
    /// The parameter has a `where` clause, which the call runs in its finished
    /// frame ([`light_call_params`]).
    checked: bool,
    /// A trailing `|c`, bound to the Capture the call packs
    /// ([`crate::param_slurpy_shape::light_slurpy_params`]).
    capture: bool,
    /// A plain `\a`, which the light call binds by value for a body that only
    /// computes with it ([`light_call_params`]).
    sigilless: bool,
    /// A plain `&f`, which takes a code value ([`light_call_params`]).
    callable: bool,
}

/// The [`LightDefParam`]s of `param_defs`, or `None` when the light bind may
/// not serve this signature.
///
/// Every parameter must be a plain positional `$` parameter with no default,
/// type, type capture, literal, `where`, sub-signature, code signature or
/// shape, and with no trait but `is raw`. Each of those has general-binder
/// behaviour this path does not reproduce: a type check or coercion, a
/// default to evaluate, `is rw`/`is copy` container handling, a sigilless or
/// `@`/`%`/`&` binding, named-argument matching, slurping. The struct is
/// destructured exhaustively so a new `ParamDef` field has to be classified
/// here before this compiles.
// Cost: O(p + t), p = parameter count, t = the parameters' total trait count.
impl LightDefParam {
    /// The plain `@x` or `%x` parameter `name`.
    // Cost: O(n), n = the name's length.
    pub(crate) fn aggregate_of(name: &str, sigil: char) -> Self {
        aggregate_param(name, sigil)
    }

    /// The nameless parameter `name` stands for, which nothing reads: its
    /// parts are what the body names
    /// ([`crate::param_parts_shape::light_parts_params`]).
    // Cost: O(n), n = the name's length.
    pub(crate) fn nameless(name: &str) -> Self {
        LightDefParam {
            bind: ScalarParamBind::Itemize,
            aggregate: None,
            ..aggregate_param(name, '@')
        }
    }

    /// The `|c` parameter whose slot is called `name`.
    // Cost: O(n), n = the name's length.
    pub(crate) fn capture_of(name: &str) -> Self {
        LightDefParam {
            bind: ScalarParamBind::Keep,
            aggregate: None,
            capture: true,
            ..aggregate_param(name, '@')
        }
    }

    /// Whether the parameter is bound to the argument itself, whose variable
    /// it then aliases (`$x is raw`).
    // Cost: O(1).
    pub fn aliases_arg(&self) -> bool {
        self.bind == ScalarParamBind::Keep
            && self.aggregate.is_none()
            && !self.capture
            && !self.sigilless
            && !self.callable
    }

    /// Whether binding a plain `Int` does nothing but name it: an untyped,
    /// `Mu` or `Int` `$x` the body only reads, without a `where`.
    // Cost: O(1).
    pub fn names_an_int(&self) -> bool {
        !self.aliases_arg()
            && !self.callable()
            && !self.sigilless()
            && !self.capture
            && !self.copy
            && !self.checked
            && self.aggregate.is_none()
            && self.user_type.is_none()
            && self.nominal.is_none_or(|n| n.name() == "Int")
    }

    /// Whether the parameter is a plain `&f`.
    // Cost: O(1).
    pub fn callable(&self) -> bool {
        self.callable
    }

    pub fn sigilless(&self) -> bool {
        self.sigilless
    }

    pub fn capture(&self) -> bool {
        self.capture
    }

    pub fn sym(&self) -> Symbol {
        self.sym
    }

    pub fn bind(&self) -> ScalarParamBind {
        self.bind
    }

    pub fn readonly(&self) -> ReadonlyKind {
        self.readonly
    }

    pub fn mu_typed(&self) -> bool {
        self.mu_typed
    }

    pub fn implicit_any(&self) -> bool {
        self.implicit_any
    }

    pub fn nominal(&self) -> Option<CoreNominal> {
        self.nominal
    }

    pub fn aggregate(&self) -> Option<char> {
        self.aggregate
    }

    pub fn copy(&self) -> bool {
        self.copy
    }

    pub fn user_type(&self) -> Option<Symbol> {
        self.user_type
    }

    pub fn checked(&self) -> bool {
        self.checked
    }
}

/// A core scalar type a light-bound parameter may declare
/// ([`LightDefParam::nominal`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CoreNominal {
    Str,
    Int,
    Num,
    UInt,
    Bool,
    Rat,
    Real,
    Numeric,
}

impl CoreNominal {
    /// The type a constraint spelling names, when it is one of these, alone
    /// or as `Int:D`: [`Self::admits`] takes defined values only, so the
    /// smiley asks for nothing more.
    // Cost: O(1).
    fn of(spelling: &str) -> Option<Self> {
        match spelling.strip_suffix(":D").unwrap_or(spelling) {
            "Str" => Some(Self::Str),
            "Int" => Some(Self::Int),
            "Num" => Some(Self::Num),
            "UInt" => Some(Self::UInt),
            "Bool" => Some(Self::Bool),
            "Rat" => Some(Self::Rat),
            "Real" => Some(Self::Real),
            "Numeric" => Some(Self::Numeric),
            _ => None,
        }
    }

    /// The type's name, without the constraint's smiley.
    // Cost: O(1).
    pub fn name(self) -> &'static str {
        match self {
            Self::Str => "Str",
            Self::Int => "Int",
            Self::Num => "Num",
            Self::UInt => "UInt",
            Self::Bool => "Bool",
            Self::Rat => "Rat",
            Self::Real => "Real",
            Self::Numeric => "Numeric",
        }
    }

    /// Whether `arg` is a plain value of exactly this type (for a role or a
    /// subset, of a core type that has it): one the type check passes with
    /// nothing to coerce, autothread or report.
    // Cost: O(1).
    pub fn admits(self, arg: &crate::value::Value) -> bool {
        use crate::value::ValueView;
        if arg.is_varref() {
            return false;
        }
        match self {
            Self::Str => matches!(arg.view(), ValueView::Str(_)),
            Self::Int => matches!(arg.view(), ValueView::Int(_) | ValueView::BigInt(_)),
            Self::Num => matches!(arg.view(), ValueView::Num(_)),
            Self::UInt => match arg.view() {
                ValueView::Int(i) => i >= 0,
                ValueView::BigInt(i) => i.sign() != num_bigint::Sign::Minus,
                _ => false,
            },
            Self::Bool => matches!(arg.view(), ValueView::Bool(_)),
            Self::Rat => matches!(arg.view(), ValueView::Rat(..)),
            Self::Real => matches!(
                arg.view(),
                ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_) | ValueView::Rat(..)
            ),
            Self::Numeric => matches!(
                arg.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::Complex(..)
            ),
        }
    }
}

pub fn light_def_params(param_defs: &[ParamDef]) -> Option<Box<[LightDefParam]>> {
    if param_defs.is_empty() {
        return None;
    }
    param_defs.iter().map(light_def_param).collect()
}

// Cost: O(t + n), t = the parameter's trait count, n = its name length.
fn light_def_param(pd: &ParamDef) -> Option<LightDefParam> {
    // A `$self` parameter binds the reserved lexical, not its own name.
    // `Mu $x` is accepted as well: `Mu` admits every value (a type object, a
    // Junction, `Nil`) without a check, coercion or autothreading, so binding
    // it is binding an untyped parameter plus recording its constraint
    // (`LightDefParam::mu_typed`).
    let mu_typed = pd.type_constraint.as_deref() == Some("Mu");
    let nominal = pd.type_constraint.as_deref().and_then(CoreNominal::of);
    if !plain_positional_shape(pd, mu_typed || nominal.is_some())
        || !is_plain_scalar_param_name(&pd.name)
        || pd.declares_self_lexical()
    {
        return None;
    }
    let is_raw = pd.has_traits();
    Some(LightDefParam {
        sym: Symbol::intern(&pd.name),
        bind: scalar_param_bind(pd),
        // A core scalar type relates to no Iterable, so the general binder
        // binds the value itself, not a readonly Scalar (#20128).
        readonly: if is_raw || nominal.is_some() {
            ReadonlyKind::Immutable
        } else {
            ReadonlyKind::Alias
        },
        mu_typed,
        nominal,
        implicit_any: !mu_typed && nominal.is_none() && !pd.block_param,
        aggregate: None,
        copy: false,
        user_type: None,
        checked: false,
        capture: false,
        sigilless: false,
        callable: false,
    })
}

/// The parameters of a signature with plain `@x`, `%x`, `P $x` (`P` a user
/// type), `$x is copy`, `$x where ...`, `\a` or `&f` ones among those [`light_def_params`] takes, or `None` for any other signature. Only the
/// light closure *call* binds it, for arguments that are such containers.
/// `names` is the signature of a closure that has no `ParamDef`s.
// Cost: O(p + t), p = parameter count, t = the parameters' total trait count
// and name lengths.
pub fn light_call_params(
    names: &[String],
    param_defs: &[ParamDef],
) -> Option<Box<[LightDefParam]>> {
    if param_defs.is_empty() {
        return names
            .iter()
            .map(|name| {
                let sigil = name.chars().next().filter(|c| matches!(c, '@' | '%'))?;
                (is_plain_scalar_param_name(&name[1..]) && !name[1..].starts_with('_'))
                    .then(|| aggregate_param(name, sigil))
            })
            .collect::<Option<Box<[_]>>>()
            .filter(|params| !params.is_empty());
    }
    let params: Box<[_]> = param_defs
        .iter()
        .enumerate()
        .map(|(i, pd)| light_call_param(pd).or_else(|| light_checked_param(param_defs, i)))
        .collect::<Option<_>>()?;
    params
        .iter()
        .any(|p| {
            p.aggregate.is_some()
                || p.copy
                || p.user_type.is_some()
                || p.checked
                || p.sigilless
                || p.callable
        })
        .then_some(params)
}

/// One parameter of a [`light_call_params`] signature.
// Cost: O(t + n), t = the parameter's trait count, n = its name length.
pub(crate) fn light_call_param(pd: &ParamDef) -> Option<LightDefParam> {
    match crate::opcode::FastParamCheck::light_aggregate_sigil(pd) {
        Some(sigil) => Some(aggregate_param(&pd.name, sigil)),
        None => light_copy_param(pd)
            .or_else(|| light_def_param(pd))
            .or_else(|| light_user_typed_param(pd))
            .or_else(|| light_sigilless_param(pd))
            .or_else(|| light_callable_param(pd)),
    }
}

/// A plain untyped `&f`.
// Cost: O(n), n = the name's length.
fn light_callable_param(pd: &ParamDef) -> Option<LightDefParam> {
    let plain = !pd.has_traits()
        && plain_positional_shape(pd, false)
        && pd
            .name
            .strip_prefix('&')
            .is_some_and(is_plain_scalar_param_name);
    plain.then(|| LightDefParam {
        aggregate: None,
        callable: true,
        ..aggregate_param(&pd.name, '&')
    })
}

/// A `$x` with no trait whose type is a plain name of no core type.
// Cost: O(|pd|): the declaration is cloned without its type.
fn light_user_typed_param(pd: &ParamDef) -> Option<LightDefParam> {
    let spelling = pd.type_constraint.as_deref()?;
    let name = spelling.strip_suffix(":D").unwrap_or(spelling);
    // A core type answers here (`Cool`, `Iterable`); a user type is only known
    // to the registry.
    if pd.has_traits()
        || pd.is_type_only()
        || nominal_type_skips_item_wrap(spelling).is_some()
        || !name
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | ':'))
    {
        return None;
    }
    let mut plain = pd.clone();
    plain.type_constraint = None;
    Some(LightDefParam {
        bind: ScalarParamBind::Nominal,
        implicit_any: false,
        user_type: Some(Symbol::intern(name)),
        ..light_def_param(&plain)?
    })
}

/// A plain `\a`, untyped or of a core type.
// Cost: O(|pd|): the declaration is cloned without its sigillessness.
fn light_sigilless_param(pd: &ParamDef) -> Option<LightDefParam> {
    if !pd.sigilless || pd.has_traits() {
        return None;
    }
    let mut plain = pd.clone();
    plain.sigilless = false;
    Some(LightDefParam {
        sym: Symbol::intern(&pd.storage_name()),
        bind: ScalarParamBind::Keep,
        sigilless: true,
        ..light_def_param(&plain)?
    })
}

/// A `$` parameter with a `where` clause the call can run in its finished
/// frame, as a light routine call does.
// Cost: O(|pd| + w + p), w = size of the clause, p = parameters.
fn light_checked_param(param_defs: &[ParamDef], i: usize) -> Option<LightDefParam> {
    if !crate::opcode::positional_prologue::positional_where_deferrable(param_defs, i) {
        return None;
    }
    let mut plain = param_defs[i].clone();
    plain.where_constraint = None;
    // An `is raw` parameter's clause sees the caller's variable itself.
    light_call_param(&plain)
        .filter(|param| param.aggregate.is_none() && param.bind != ScalarParamBind::Keep)
        .map(|param| LightDefParam {
            checked: true,
            capture: false,
            ..param
        })
}

/// A `$x is copy`, untyped or of a core type. The call records the type, which
/// every store into the parameter checks.
// Cost: O(|pd|): the declaration is cloned without its trait.
fn light_copy_param(pd: &ParamDef) -> Option<LightDefParam> {
    if !matches!(pd.traits.as_slice(), [t] if t == "copy") {
        return None;
    }
    let mut plain = pd.clone();
    plain.traits.clear();
    Some(LightDefParam {
        copy: true,
        ..light_def_param(&plain)?
    })
}

// Cost: O(n), n = the name's length.
fn aggregate_param(name: &str, sigil: char) -> LightDefParam {
    LightDefParam {
        sym: Symbol::intern(name),
        bind: ScalarParamBind::Keep,
        readonly: ReadonlyKind::Alias,
        mu_typed: false,
        nominal: None,
        implicit_any: false,
        aggregate: Some(sigil),
        copy: false,
        user_type: None,
        checked: false,
        capture: false,
        sigilless: false,
        callable: false,
    }
}

/// Whether every `ParamDef` is a `$^name` placeholder with nothing else on it
/// (`{ $^a + $^b }`), a signature the light closure *call* binds as the
/// general binder does: each argument itemized, in order (#13286). The light
/// closure bind does not serve it: the binder also publishes the twigil-less
/// alias and the call marks both names readonly, which only a body that
/// reaches names can observe.
// Cost: O(p + t), p = parameter count, t = the parameters' total trait count.
pub fn placeholder_defs_are_plain(param_defs: &[ParamDef]) -> bool {
    !param_defs.is_empty()
        && param_defs.iter().all(|pd| {
            def_is_plain_positional(pd)
                && pd.no_traits()
                && pd
                    .name
                    .strip_prefix('^')
                    .is_some_and(|bare| is_plain_scalar_param_name(bare) && !bare.starts_with('_'))
        })
}

/// Whether `pd`, whatever its name, is a positional parameter with no
/// default, type, type capture, literal, `where`, sub-signature, code
/// signature or shape, and with no trait but `is raw`.
// Cost: O(t), t = the parameter's trait count.
pub fn def_is_plain_positional(pd: &ParamDef) -> bool {
    plain_positional_shape(pd, false)
}

/// [`def_is_plain_positional`], with the type constraint ignored when
/// `type_checked_elsewhere` (the caller has vetted it).
// Cost: O(t), t = the parameter's trait count.
fn plain_positional_shape(pd: &ParamDef, type_checked_elsewhere: bool) -> bool {
    let ParamDef {
        trait_host: _,
        name: _,
        target: _,
        default,
        multi_invocant: _,
        required: _,
        named,
        named_alias,
        slurpy,
        double_slurpy,
        onearg,
        sigilless,
        type_constraint,
        type_capture,
        type_capture_smiley: _,
        literal_value,
        sub_signature,
        where_constraint,
        traits,
        trait_args,
        optional_marker,
        outer_sub_signature,
        code_signature,
        is_invocant,
        // A `does` target is written back through its argument's container.
        does_target,
        // Only a slurpy, refused below, has it.
        elems_exposed: _,
        elems_slipped: _,
        implicit_invocant: _,
        shape_constraints,
        // Only the implicit nominal type of an *unpassed* optional depends on
        // it, and an optional parameter is refused below.
        block_param: _,
        // The compiled `where` / default / shape chunks; their source
        // expressions are refused below.
        code: _,
        spans: _,
    } = pd;
    !named
        && !named_alias
        && !slurpy
        && !double_slurpy
        && !onearg
        && !sigilless
        && !optional_marker
        && !is_invocant
        && !does_target
        && default.is_none()
        && (type_checked_elsewhere || type_constraint.is_none())
        && type_capture.is_none()
        && literal_value.is_none()
        && sub_signature.is_none()
        && where_constraint.is_none()
        && outer_sub_signature.is_none()
        && code_signature.is_none()
        && shape_constraints.is_none()
        && trait_args.is_empty()
        && traits.iter().all(|t| t == "raw")
}

/// Whether a `ParamDef::name` is a plain `$` scalar's sigil-less name.
///
/// That rejects every sigil (`@x`, `%x`, `&x`) and twigil (`!x`, `.x`, `^x`,
/// `:x`), the topic `_`, `self` (which the binder mirrors onto the reserved
/// lexical key) and the parser's synthetic `__type_only__` / `__subsig__` /
/// `__type_capture__…` names. A WhateverCode's `__wc_N` and other
/// `_`-prefixed identifiers are accepted: their itemization (or exemption from
/// it) is [`scalar_param_bind`]'s to decide.
// Cost: O(n), n = the name's length.
pub fn is_plain_scalar_param_name(name: &str) -> bool {
    let mut chars = name.chars();
    match chars.next() {
        Some(c) if c.is_alphabetic() || c == '_' => {}
        _ => return false,
    }
    // (`$points-per-step`, `$isn't`.)
    chars.all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        && name != "_"
        && name != "self"
        && !crate::ast::is_param_placeholder_name(name)
}
