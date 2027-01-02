use crate::symbol::Symbol;
pub mod quote_processing;
use crate::token_kind::TokenKind;
use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};

/// The pattern for a statement that runs its statements in order in the
/// enclosing scope: a plain [`Stmt::SyntheticBlock`] or a typed desugaring
/// stored the same way ([`Stmt::WillGroup`], [`Stmt::BindGroup`],
/// [`Stmt::ReadonlyBindGroup`], [`Stmt::DestructureGroup`],
/// [`Stmt::GroupDecl`], [`Stmt::TermDeclGroup`], [`Stmt::MethodAssignGroup`],
/// [`Stmt::LoopCondDeclGroup`], [`Stmt::AttributeDeclGroup`], [`Stmt::DeclCompoundGroup`],
/// [`Stmt::PackageHeaderGroup`]),
/// binding the statements. Code that only flattens or walks a sequence matches
/// with this, so a desugaring that gets a typed variant (ADR-21128) is seen by every such site at once; code
/// that needs to know *which* desugaring a block is matches its variant.
#[macro_export]
#[doc(hidden)]
macro_rules! sequence {
    ($stmts:pat) => {
        $crate::ast::Stmt::SyntheticBlock($stmts)
            | $crate::ast::Stmt::WillGroup($stmts)
            | $crate::ast::Stmt::BindGroup($stmts)
            | $crate::ast::Stmt::ReadonlyBindGroup($stmts)
            | $crate::ast::Stmt::DestructureGroup($stmts)
            | $crate::ast::Stmt::GroupDecl($stmts)
            | $crate::ast::Stmt::TermDeclGroup($stmts)
            | $crate::ast::Stmt::MethodAssignGroup($stmts)
            | $crate::ast::Stmt::LoopCondDeclGroup($stmts)
            | $crate::ast::Stmt::AttributeDeclGroup($stmts)
            | $crate::ast::Stmt::DeclCompoundGroup($stmts)
            | $crate::ast::Stmt::PackageHeaderGroup($stmts)
    };
}
pub use crate::sequence;

/// Default value for `IndexAssign.is_positional` when the field is missing
/// from a serialized AST. Most legacy IndexAssign nodes were created from
/// positional subscripts, so `true` is the safe default.
fn default_is_positional() -> bool {
    true
}

/// Marker argument appended to a `__mutsu_subscript_adverb` call when the
/// subscript was written with `[...]`. The value adverbs (`:kv` / `:p` / `:k` /
/// `:v`) need the bracket for the same reason `:exists` does: a target that is
/// not `Positional` is a one-element list holding itself under `[0]`, while
/// `<a>` on it stays a key lookup. Passed as a marker string alongside the
/// call's other tagged extras rather than as a fixed argument slot, so the
/// existing positional arguments keep their indices.
pub const SUBSCRIPT_POSITIONAL_MARKER: &str = "__subscript_positional__";

/// Marker argument appended to a `__mutsu_subscript_adverb` call when the
/// subscript was written with `{...}` or `<...>`. See
/// [`SUBSCRIPT_POSITIONAL_MARKER`].
pub const SUBSCRIPT_ASSOCIATIVE_MARKER: &str = "__subscript_associative__";

/// Prefix of the marker argument the compiler appends to a
/// `__mutsu_subscript_adverb` call, followed by the index of the import-set
/// chain (`CompiledCode::lexical_import_chains`) the call site sees, so the
/// builtin can find the `postcircumfix` candidates a `use` imported.
pub const SUBSCRIPT_LEXICAL_CHAIN_MARKER: &str = "__subscript_lexchain__";

/// Marker argument the compiler appends to a positional
/// `__mutsu_subscript_adverb` call in a fatal scope (a `try` block, `use
/// fatal`): a slice one of whose elements is a Failure throws it.
pub const SUBSCRIPT_FATAL_MARKER: &str = "__subscript_fatal__";

/// Marker argument appended to a `__mutsu_subscript_adverb` call whose key is
/// written as words that may be numbers (`%h<1>:k`): such a word is read as
/// `val` does, so the key reported is the `IntStr` `1`, where `%h{"1"}:k`
/// reports the string.
pub const SUBSCRIPT_WORDS_MARKER: &str = "__subscript_words__";

/// A process-global counter assigning each `my class`/lexical `ClassDecl`
/// declaration site a stable id at parse time. Two distinct source
/// declarations get distinct ids; a single declaration inside a loop keeps one
/// id across re-executions (the AST node, and thus its `decl_id` value, is
/// shared). Used to give same-named lexical classes in different scopes their
/// own type identity. See `Interpreter::exec_register_class_op`.
static CLASS_DECL_ID_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

/// Allocate the next class-declaration site id (always non-zero; 0 means
/// "no stable site", e.g. a runtime-synthesized or deserialized node).
pub fn next_class_decl_id() -> u64 {
    // The unit-local analysis counter starts at 1 for the same reason this
    // global does: 0 is the "no stable site" sentinel and must not be mintable.
    crate::anon_names::next_id(crate::anon_names::AnonKind::DeclId, &CLASS_DECL_ID_COUNTER)
}

/// Draw from the process-global declaration-site counter directly, bypassing
/// the analysis-only unit-local mode. For ids minted at compile or run time
/// that share a namespace with `decl_id` (a role's `role_id`, see
/// `crate::compile_session::next_role_id`).
pub fn next_global_decl_id() -> u64 {
    CLASS_DECL_ID_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// Serde for a declaration-site id (`ClassDecl`/`RoleDecl::decl_id`).
///
/// An id minted by a content-addressed module parse means the same in every
/// process, and the bytecode compiled from that AST refers to it, so it is
/// stored and restored as is (ADR-11756 §2.3). Any other id came from the
/// process-global counter and means nothing in another process: a node read
/// back mints a fresh one, exactly as re-parsing the source would (#9733).
/// 0 is no id but the mark of a node without a site of its own (the subset of
/// an attribute's `where`), and stays 0.
pub mod decl_id_serde {
    use serde::{Deserialize, Deserializer, Serializer};

    pub fn serialize<S: Serializer>(id: &u64, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_u64(*id)
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<u64, D::Error> {
        let id = u64::deserialize(deserializer)?;
        Ok(if id == 0 || crate::anon_names::is_content_id(id) {
            id
        } else {
            crate::ast::next_class_decl_id()
        })
    }
}

/// Specifies how delegation (`handles`) should forward methods.
/// The scope a named `sub` was declared with, when it is not the default `my`
/// (ADR-10723 Stage 2: a field of the declaration, not a marker trait).
#[derive(
    Debug,
    Clone,
    Copy,
    Default,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum SubScope {
    /// `sub f`: lexical.
    #[default]
    My,
    /// `my sub f`: lexical, as [`SubScope::My`], with the declarator written
    /// (a trait handler reads it as `$*SCOPE`, #20471).
    WrittenMy,
    /// `our sub f`: also installed in the package.
    Our,
    /// `anon sub f`: built but never installed.
    Anon,
}

impl SubScope {
    /// Lexically scoped (`sub f` / `my sub f`).
    // Cost: O(1).
    pub fn is_lexical(self) -> bool {
        matches!(self, SubScope::My | SubScope::WrittenMy)
    }

    /// The declarator as written, which a routine trait handler reads as
    /// `$*SCOPE`: empty for a bare `sub f`.
    // Cost: O(1).
    pub fn written(self) -> &'static str {
        match self {
            SubScope::My => "",
            SubScope::WrittenMy => "my",
            SubScope::Our => "our",
            SubScope::Anon => "anon",
        }
    }
}

/// The sigil a `constant` declaration was written with (ADR-10723 Stage 2:
/// a field of `Stmt::VarDecl`, not the `__constant` / `__constant_sigil`
/// marker traits). The declaration's `name` strips a `$`, so a scalar
/// `constant $x` and a sigilless `constant x` would otherwise collide.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum ConstantSigil {
    /// `constant x`: a term, stored in the term namespace.
    Term,
    /// `constant $x`.
    Scalar,
    /// `constant @x`.
    Array,
    /// `constant %x`.
    Hash,
    /// `constant &x`.
    Code,
}

impl ConstantSigil {
    /// The sigil of the source spelling, empty for a term.
    // Cost: O(1).
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Term => "",
            Self::Scalar => "$",
            Self::Array => "@",
            Self::Hash => "%",
            Self::Code => "&",
        }
    }

    /// The constant a sigil byte of the source spelling declares; any
    /// non-sigil byte is a term.
    // Cost: O(1).
    pub fn from_sigil(sigil: u8) -> Self {
        match sigil {
            b'$' => Self::Scalar,
            b'@' => Self::Array,
            b'%' => Self::Hash,
            b'&' => Self::Code,
            _ => Self::Term,
        }
    }
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum HandleSpec {
    /// Forward a method by name (same name on both sides).
    Name(String),
    /// Expand the value of an expression into method names.
    ///
    /// Raku permits capture slips in a parenthesized `handles` list, such as
    /// `handles ('name', |SomeType.methods)`. The expression is evaluated when
    /// the declaration is composed, just like the rest of the declaration's
    /// traits.
    Expr(Box<Expr>),
    /// Rename: expose `exposed` on the class, forwarding to `target` on the delegate.
    Rename { exposed: String, target: String },
    /// Forward every method the given type can do and the class itself does
    /// not have (rakudo's `handles TypeObject`).
    Type(String),
    /// Forward all methods whose name matches the regex pattern.
    Regex(String),
    /// Wildcard: forward all unknown methods.
    Wildcard,
}

/// How a parameter's target was written, for the forms whose spelling the
/// execution `name` only encodes as a placeholder (ADR-10723 Stage 2).
///
/// The execution layer still binds under the placeholder (`__type_only__`,
/// `__subsig__`, `@`, `__type_capture__T`); this records which form the
/// placeholder stands for, so the RakuAST view reads the form and never has to
/// recognize a placeholder name.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
pub enum ParamTarget {
    /// A variable or sigilless term: `name` is it.
    #[default]
    Variable,
    /// A bare type with no target: `sub f(Int)`.
    TypeOnly,
    /// A bare `::T` capture with no target: `sub f(::T)`.
    TypeCapture,
    /// An anonymous `(…)` destructuring parameter.
    Parens,
    /// An anonymous `[…]` destructuring parameter.
    Brackets,
    /// A bare sigil with no name: `$`, `@` or `%` (the character).
    Anonymous(char),
    /// A literal-value parameter: `multi f(0)`, `-> 'add' { }`.
    Literal,
    /// Not written at all: the invocant of a method the runtime generates, such
    /// as an attribute's accessor.
    Generated,
}

impl ParamTarget {
    /// The form a parameter bound under the execution name `name` was written
    /// in, for the placeholder names of an anonymous `$` / `@` / `%`.
    // Cost: O(1).
    pub fn of_name(name: &str) -> Self {
        match name {
            ANON_SCALAR_PARAM => ParamTarget::Anonymous('$'),
            ANON_ARRAY_PARAM => ParamTarget::Anonymous('@'),
            ANON_HASH_PARAM => ParamTarget::Anonymous('%'),
            LITERAL_PARAM => ParamTarget::Literal,
            _ => ParamTarget::Variable,
        }
    }
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct ParamDef {
    pub name: String,
    /// How the target was written; see [`ParamTarget`].
    #[serde(default)]
    pub target: ParamTarget,
    pub default: Option<Expr>,
    pub multi_invocant: bool,
    pub required: bool,
    pub named: bool,
    /// True when a named parameter uses the alias form (`:key($value)`).
    /// Named variable parameters with a following sub-signature (`:$key
    /// ($value)`) destructure instead; both forms otherwise share
    /// `sub_signature`.
    #[serde(default)]
    pub named_alias: bool,
    pub slurpy: bool,
    pub double_slurpy: bool,
    /// True for single-argument rule slurpy (`+@a`, `+%h`, etc.)
    pub onearg: bool,
    pub sigilless: bool,
    pub type_constraint: Option<String>,
    /// The name a `::T` type capture binds, with NO `::` prefix and no type
    /// smiley — `None` on a parameter that captures nothing.
    ///
    /// This is deliberately a field of its own rather than a `"::T"` spelling
    /// inside [`ParamDef::type_constraint`]: a parameter can carry a capture
    /// *and* a nominal type at the same time (`method m(::T Foo:D: $x)`, #7984),
    /// which a single `Option<String>` cannot express. `type_constraint` is
    /// therefore only ever the nominal half.
    #[serde(default)]
    pub type_capture: Option<String>,
    /// The smiley written on the capture itself (`::T:D $x` -> `'D'`), kept
    /// for the RakuAST view's `Type::Capture` node. The binder reads the
    /// definedness from [`ParamDef::type_constraint`] (`Any:D`, #19020).
    #[serde(default)]
    pub type_capture_smiley: Option<char>,
    pub literal_value: Option<Literal>,
    pub sub_signature: Option<Vec<ParamDef>>,
    pub where_constraint: Option<Box<Expr>>,
    pub traits: Vec<String>,
    /// The `Parameter` object this declaration's custom traits mutated: the
    /// host's `ParamTraitMeta`, read through `ParamDefHostExt::trait_meta`.
    /// Shared by clones; not serialized.
    #[serde(skip)]
    pub trait_host: host_slot::HostCell,
    /// The captured argument for a *custom* (non-builtin) parameter trait that
    /// carries one, e.g. the `<!>` in `is option<!>` (Getopt::Long, #8560) or
    /// the `('utf8')` in a hypothetical `is myencoding('utf8')`. Sparse: only
    /// traits with an argument appear here, keyed by name so a trait without
    /// one still dispatches with the plain `True` `check_param_custom_traits`
    /// already passed. A builtin trait's own argument (`is encoded('utf8')`)
    /// is handled natively and never reaches this field.
    #[serde(default)]
    pub trait_args: Vec<(String, Expr)>,
    pub optional_marker: bool,
    pub outer_sub_signature: Option<Vec<ParamDef>>,
    pub code_signature: Option<(Vec<ParamDef>, Option<String>)>,
    /// True when this parameter is the explicit invocant (e.g. `$self:` in a method signature).
    pub is_invocant: bool,
    /// True for an invocant the parser synthesized (`method (Foo:D:)`): the
    /// source never named it. Only meaningful with `is_invocant`.
    #[serde(default)]
    pub implicit_invocant: bool,
    /// True for a parameter its routine body applies `does` to (ADR-14144);
    /// derived by `does_target::mark_does_targets`, not written.
    #[serde(default)]
    pub does_target: bool,
    /// True for a plain `*@x` whose routine body may write an element of
    /// `@x`, or hand out an element's container, other than through a use
    /// that only reads it (#23118), and for a plain positional `@x` or `$x`
    /// whose elements the body writes
    /// ([`ParamDef::takes_element_containers`]); derived by
    /// `slurpy_elems::mark_exposed_slurpies`, not written.
    #[serde(default)]
    pub elems_exposed: bool,
    /// True for a plain `*%x` whose routine body passes `|%x` on, so that the
    /// call there may write the elements (#23285); derived with
    /// `elems_exposed`.
    #[serde(default)]
    pub elems_slipped: bool,
    /// Shape constraint for array parameters, e.g. `@a[3]`, `@a[4,4]`, `@a[*]`, `@a[$n]`.
    pub shape_constraints: Option<Vec<Expr>>,
    /// True when this parameter belongs to a block (pointy/bare), whose
    /// implicit nominal type is Mu, not Any. An unpassed untyped optional
    /// seeds Mu for blocks and Any for routines.
    #[serde(default)]
    pub block_param: bool,
    /// The precompiled chunks of this parameter's `where` clause, default and
    /// shape dimensions (ADR-0133). Shared by every clone of this parse node;
    /// filled by the compiler when it compiles the routine owning the
    /// signature. Code that rewrites one of those expressions must reset it.
    #[serde(default)]
    pub code: host_slot::HostCell,
    /// Where the parameter was written (ADR-10723 Stage 2); not part of its
    /// identity.
    #[serde(default)]
    pub spans: parsed::ParamSpans,
}

impl ParamDef {
    /// Whether a signature binds a name per activation: a type capture or a
    /// sigilless parameter, at any depth of its sub-signatures.
    // Cost: O(p), p = parameters at every depth.
    pub fn any_binds_per_activation_name(params: &[ParamDef]) -> bool {
        params.iter().any(|p| {
            p.type_capture.is_some()
                || p.sigilless
                || p.sub_signature
                    .as_ref()
                    .is_some_and(|sub| Self::any_binds_per_activation_name(sub))
        })
    }

    /// Whether rakudo binds this scalar parameter straight to the argument's
    /// value, with no `Scalar` of its own: a nominally typed (not `Any` / `Mu`),
    /// readonly (no `is copy` / `is rw` / `is raw`) positional or named scalar.
    /// Then `$p =:= Int` is True when the argument is that type object (#16959).
    // Cost: O(t), t = traits of the parameter.
    pub fn binds_directly_to_argument(&self) -> bool {
        !self.sigilless
            && !self.slurpy
            && !self.double_slurpy
            && !self.onearg
            && !self.name.starts_with(['@', '%', '&'])
            && self.sub_signature.is_none()
            && self.type_capture.is_none()
            && self
                .type_constraint
                .as_deref()
                .is_some_and(|t| !matches!(t, "Any" | "Mu"))
            && !self
                .traits
                .iter()
                .any(|t| matches!(t.as_str(), "copy" | "rw" | "raw" | "readonly"))
    }
}

/// The external argument key a named parameter's spelling denotes: the name with
/// its sigil, `:` marker and twigil stripped. `:@hi` answers to the key `hi`
/// exactly as `:$hi` does, so every site that matches a caller's key against a
/// signature has to strip the same way — a second, sigil-blind copy of this rule
/// is what made `sub h(:h(:@hi))` reject `h(hi => …)` as an unexpected named
/// argument while `:h(:$hi)` accepted it.
pub fn named_param_external_key(name: &str) -> &str {
    name.trim_start_matches(|c: char| "$@%&:".contains(c))
        .trim_start_matches(['!', '.', '*'])
}

/// The execution names of an anonymous `$` / `@` / `%` parameter.
pub const ANON_SCALAR_PARAM: &str = "__ANON_STATE#";
pub const ANON_ARRAY_PARAM: &str = "@__ANON_ARRAY__";
pub const ANON_HASH_PARAM: &str = "%__ANON_HASH__";
/// The execution name of a parameter written as a bare type (`sub f(Int)`).
pub const TYPE_ONLY_PARAM: &str = "__type_only__";
/// The execution-name prefix of a bare `::T` capture; the capture name follows.
pub const TYPE_CAPTURE_PREFIX: &str = "__type_capture__";
/// The execution name of an anonymous `(…)` destructuring parameter.
pub const PARENS_PARAM: &str = "__subsig__";
/// The execution name of an anonymous `[…]` destructuring parameter.
pub const BRACKETS_PARAM: &str = "@";
/// The execution name of a literal-value parameter (`multi f(0)`, `-> 'add' { }`).
pub const LITERAL_PARAM: &str = "__literal__";

/// Whether `name` is one of the placeholder names a parameter without a written
/// variable executes under (ADR-15761): the one name-based test, for consumers
/// that only receive a name.
// Cost: O(1).
pub fn is_param_placeholder_name(name: &str) -> bool {
    matches!(name, PARENS_PARAM | TYPE_ONLY_PARAM | LITERAL_PARAM)
        || name.starts_with(TYPE_CAPTURE_PREFIX)
}

/// True when a *signature* declares a parameter the source spelled `$self`,
/// including one nested in a destructuring sub-signature (`sub f([$self, $x])`).
///
/// Such a parameter is stored under the reserved
/// [`crate::env_key_names::LEX_SELF`] key ([`ParamDef::storage_name`], ADR-0061).
pub fn signature_declares_self_lexical(param_defs: &[ParamDef]) -> bool {
    param_defs.iter().any(|pd| {
        pd.declares_self_lexical()
            || pd
                .sub_signature
                .as_deref()
                .is_some_and(signature_declares_self_lexical)
    })
}

/// True when a bare parameter-NAME list declares a `$self` lexical.
///
/// The legacy binding path carries a single pointy-block parameter
/// (`-> $self { }`) as a bare name with no `ParamDef` at all, so the list has to
/// be consulted too. A `self` in a METHOD's parameter list is the *injected*
/// invocant rather than a lexical; `?CLASS` is injected alongside it and is the
/// existing marker for that shape (see `Compiler::lexically_in_method`).
pub fn param_names_declare_self_lexical(params: &[String]) -> bool {
    !params.iter().any(|p| p == "?CLASS") && params.iter().any(|p| p == "self")
}

/// Build the read expression for a `$`-sigiled scalar whose bare (sigil-less)
/// name is `name`, applying the reserved-`$self` rename: `self` is a *term*, so
/// a `$`-sigiled `self` is a user lexical and takes [`crate::env_key_names::LEX_SELF`]
/// rather than the invocant's key (ADR-0061).
pub fn scalar_var_expr(name: String) -> Expr {
    if name == "self" {
        Expr::Var(crate::env_key_names::LEX_SELF.to_string())
    } else {
        Expr::Var(name)
    }
}

impl ParamDef {
    /// A parameter with nothing written yet but its execution `name`: what the
    /// parser starts every parameter from.
    // Cost: O(|name|).
    pub fn blank(name: String) -> Self {
        ParamDef {
            target: ParamTarget::of_name(&name),
            multi_invocant: true,
            sigilless: false,
            ..Self::sigilless_term(&name)
        }
    }

    /// True for a parameter written as a bare type (`sub f(Int)`).
    // Cost: O(1).
    pub fn is_type_only(&self) -> bool {
        self.target == ParamTarget::TypeOnly
    }

    /// True for a parameter written as a bare `::T` capture.
    // Cost: O(1).
    pub fn is_bare_type_capture(&self) -> bool {
        self.target == ParamTarget::TypeCapture
    }

    /// True for a literal-value parameter (`multi f(0)`).
    // Cost: O(1).
    pub fn is_literal(&self) -> bool {
        self.target == ParamTarget::Literal
    }

    /// Turn this parameter into a literal-value parameter matching `value`
    /// (a role parameter whose bare type names a constant, `role R[Foo]`):
    /// it executes under the literal placeholder and has no type of its own.
    // Cost: O(1).
    pub fn make_literal(&mut self, value: Literal) {
        self.target = ParamTarget::Literal;
        self.name = LITERAL_PARAM.to_string();
        self.type_constraint = None;
        self.literal_value = Some(value);
    }

    /// True for an anonymous `(…)` destructuring parameter.
    // Cost: O(1).
    pub fn is_parens(&self) -> bool {
        self.target == ParamTarget::Parens
    }

    /// The parameter `True` / `False` written where a type goes: a `Bool` the
    /// argument is then smartmatched against, which `True` always passes and
    /// `False` never does.
    // Cost: O(1).
    pub fn bool_literal(value: bool) -> Self {
        let mut p = Self::type_only();
        p.type_constraint = Some("Bool".to_string());
        p.where_constraint = Some(Box::new(Expr::Literal(Literal::truth(value))));
        p
    }

    /// The name a [`Self::bool_literal`] parameter was written as.
    // Cost: O(1).
    pub fn bool_literal_name(&self) -> Option<&'static str> {
        if !self.is_type_only() || self.type_constraint.as_deref() != Some("Bool") {
            return None;
        }
        let Some(Expr::Literal(literal)) = self.where_constraint.as_deref() else {
            return None;
        };
        match literal.view() {
            LitView::Bool(true) => Some("True"),
            LitView::Bool(false) => Some("False"),
            _ => None,
        }
    }

    /// The parameter a bare type is: `sub f(Int)` binds nothing.
    // Cost: O(1).
    pub fn type_only() -> Self {
        ParamDef {
            target: ParamTarget::TypeOnly,
            ..Self::blank(TYPE_ONLY_PARAM.to_string())
        }
    }

    /// The parameter a bare `::T` capture is: `sub f(::T)` binds the type
    /// under the name `T` and no variable.
    // Cost: O(|capture|).
    pub fn bare_type_capture(capture: &str) -> Self {
        ParamDef {
            target: ParamTarget::TypeCapture,
            type_capture: Some(capture.to_string()),
            type_capture_smiley: None,
            ..Self::blank(format!("{TYPE_CAPTURE_PREFIX}{capture}"))
        }
    }

    /// The anonymous destructuring parameter `(…)` / `[…]` over `sub_params`.
    // Cost: O(1).
    pub fn destructure(sub_params: Vec<ParamDef>, brackets: bool) -> Self {
        let (target, name) = if brackets {
            (ParamTarget::Brackets, BRACKETS_PARAM)
        } else {
            (ParamTarget::Parens, PARENS_PARAM)
        };
        ParamDef {
            target,
            sub_signature: Some(sub_params),
            ..Self::blank(name.to_string())
        }
    }

    /// The plain sigilless parameter `\name`: untyped, no default, no traits.
    // Cost: O(|name|).
    pub fn sigilless_term(name: &str) -> Self {
        ParamDef {
            implicit_invocant: Default::default(),
            does_target: Default::default(),
            elems_exposed: Default::default(),
            elems_slipped: Default::default(),
            target: Default::default(),
            spans: Default::default(),
            trait_host: Default::default(),
            type_capture: None,
            type_capture_smiley: None,
            name: name.to_string(),
            default: None,
            multi_invocant: false,
            required: false,
            named: false,
            named_alias: false,
            slurpy: false,
            double_slurpy: false,
            onearg: false,
            sigilless: true,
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
        }
    }

    /// The slurpy parameter `*@name` or `*%name`, such as the `@_` and `%_` a
    /// routine without a signature takes.
    // Cost: O(|name|).
    pub fn slurpy(name: &str) -> Self {
        ParamDef {
            slurpy: true,
            ..Self::blank(name.to_string())
        }
    }

    /// The plain required positional parameter `$name`: untyped, no default,
    /// no traits.
    // Cost: O(|name|).
    pub fn plain_positional(name: &str) -> Self {
        ParamDef {
            name: name.to_string(),
            multi_invocant: true,
            required: true,
            sigilless: false,
            ..Self::sigilless_term(name)
        }
    }

    /// The type constraint to register in the **assignment-time** lane when this
    /// parameter binds (`Interpreter::bind_param_type_constraint`).
    ///
    /// `None` for a SIGILLESS parameter (`Associative \container`), which is a
    /// raw alias rather than a container of its own: Rakudo checks its declared
    /// type once, when the argument binds, and every later write through the
    /// alias goes straight into the CALLER's container and is checked against
    /// *that* container's constraint. Registering the declared type here invents
    /// a constraint Rakudo does not have — `sub h(Associative \c) { c = Empty }`
    /// died with "Type check failed in assignment to $container; expected
    /// Associative but got Slip" where Rakudo stores the Slip into the caller's
    /// untyped scalar.
    ///
    /// The decision has to be made from `sigilless`, not from the name: a scalar
    /// parameter's env key drops its `$`, so `$p` and `\p` reach the binder
    /// spelled identically.
    ///
    /// A `$`-sigiled `is rw` / `is raw` parameter is the same kind of alias
    /// ([`Self::binds_caller_container`]): `sub g(Str:D $s is rw) { $s = 5 }`
    /// checks `Str:D` when `$z` binds, then stores the Int into the caller's
    /// untyped `$z` (#10146). A typed caller container (`my Str $t`) still
    /// rejects the write: the binder carries the SOURCE's constraint over, and
    /// the positional-light path registers it on the alias cell.
    ///
    /// Borrowed from the `ParamDef`, which outlives every binder use of it:
    /// the binder only ever reads the text and hands it to the env, so copying
    /// it made a `String` per typed parameter bind — the single largest source
    /// of `String::clone` in a `JSON::Fast` decode (#8898).
    pub fn assignment_type_constraint(&self) -> Option<&str> {
        if self.sigilless
            || (self.name.starts_with(['@', '%']) && self.traits.iter().any(|t| t == "copy"))
            || (self.binds_caller_container() && !self.name.starts_with(['@', '%', '&']))
        {
            return None;
        }
        // An untyped `$` parameter `is copy` gets a fresh container whose `of`
        // is `Any`, a parameter's implicit type: `$p = Mu` dies and
        // `$p.VAR.of` is `Any`, as on rakudo (#19046). A block's is `Mu`.
        if self.type_constraint.is_none()
            && !self.name.starts_with(['@', '%', '&'])
            && self.traits.iter().any(|t| t == "copy")
        {
            return Some(if self.block_param { "Mu" } else { "Any" });
        }
        self.type_constraint.as_deref()
    }

    /// The implicit binding type of a code-sigil pointy parameter is Callable.
    pub fn pointy_type_constraint(&self) -> Option<&str> {
        self.type_constraint
            .as_deref()
            .or_else(|| self.name.starts_with('&').then_some("Callable"))
    }

    /// The type of the container a block's parameter gets. That of an untyped
    /// `$x is copy` takes any `Mu` and is that again after `$x = Nil`.
    // Cost: O(t), t = traits of the parameter.
    pub fn pointy_container_type(&self) -> Option<&str> {
        self.pointy_type_constraint().or_else(|| {
            (!self.sigilless
                && !self.name.starts_with(['@', '%'])
                && self.traits.iter().any(|t| t == "copy"))
            .then_some("Mu")
        })
    }

    /// True when the *source* declares a parameter spelled `$self` — an explicit
    /// invocant (`method m($self: $n)`, `method symbol(::?CLASS $self: ...)`) or
    /// an ordinary parameter (`sub ($self)`, `-> $self, $x`). A parser-synthesized
    /// anonymous invocant is excluded: it is named `self` only because that is the
    /// invocant's env key, and it declares no lexical (ADR-0061). Nor does a
    /// sigilless `\self`: it declares the term `self`, stored under its term
    /// key like any other sigilless parameter (#20540).
    pub fn declares_self_lexical(&self) -> bool {
        self.name == "self" && !self.is_implicit_invocant() && !self.sigilless
    }

    /// The storage key of the lexical this parameter binds (ADR-12441): a
    /// sigilless parameter (`\x`, `+x`, `|x`) declares the TERM `x`, kept
    /// under its term key `\x` so a same-named `$x` is a different variable;
    /// every other parameter is stored under its name.
    // Cost: O(|name|).
    pub fn storage_name(&self) -> std::borrow::Cow<'_, str> {
        if self.sigilless && !self.name.is_empty() {
            std::borrow::Cow::Owned(crate::term_names::term_key(&self.name))
        } else if self.declares_self_lexical() {
            // `$self` is a user lexical, never the `self` term (ADR-0061).
            std::borrow::Cow::Borrowed(crate::env_key_names::LEX_SELF)
        } else {
            std::borrow::Cow::Borrowed(&self.name)
        }
    }

    /// True for an invocant the parser *synthesized* (`method (Foo:D:)`,
    /// `method (::?CLASS:)`): the source never named it, so it is anonymous
    /// to introspection (`Parameter.name` is empty, `.raku` renders `$:`)
    /// even though it is stored under the env key `self`.
    // Cost: O(1).
    pub fn is_implicit_invocant(&self) -> bool {
        self.implicit_invocant
    }

    /// Whether this parameter captures the class a method was resolved on
    /// (`::?CLASS`, with or without a `:D` / `:U` smiley), the invocant of
    /// every role method written `method m(::?CLASS:D: ...)`.
    // Cost: O(1).
    pub fn captures_class_fixture(&self) -> bool {
        self.captured_type_name()
            .is_some_and(|name| name == "?CLASS" || name.starts_with("?CLASS:"))
    }

    /// The name a `::T` type capture on this parameter binds, if any.
    ///
    /// The single oracle for "does this parameter capture a type, and under what
    /// name". Prefer it over reading [`ParamDef::type_constraint`] and stripping
    /// a `::` prefix: that spelling cannot hold a capture and a nominal type at
    /// once, which is exactly what `method m(::T Foo:D: $x)` needs (#7984).
    ///
    /// The fallback covers the two constraint spellings the parser still keeps
    /// in `type_constraint` with their `::` prefix intact, because dispatch also
    /// consumes them as nominal constraints: the pseudo-types `::?CLASS` /
    /// `::?ROLE` (with an optional smiley) and the indirect form `::(expr)`.
    /// Those are not ident captures, and their long-standing behavior — binding
    /// a capture under the post-`::` spelling, which makes the constraint a
    /// no-op type check — is preserved verbatim.
    pub fn captured_type_name(&self) -> Option<&str> {
        if let Some(name) = self.type_capture.as_deref() {
            return Some(name);
        }
        self.type_constraint
            .as_deref()
            .and_then(crate::qualified::type_capture_name)
    }

    /// True when this parameter is a capture that carries a subsignature, i.e.
    /// `|c(...)` or the anonymous `|(...)` — both sigilless slurpies.  Such a
    /// parameter consumes all remaining arguments and delegates dispatch to its
    /// subsignature, so for arity counting it behaves like a slurpy capture.
    /// A plain destructuring parameter `($a, $b)` — also recorded under the
    /// synthetic `__subsig__` name but NOT slurpy — consumes exactly one
    /// positional argument and is deliberately excluded.
    /// True for every parameter that binds a *variable* number of arguments:
    /// `*@a` / `*%h` (`slurpy`), `**@a` (`double_slurpy`), and the
    /// single-argument-rule `+@a` / `+%h` (`onearg`).
    ///
    /// `+@a` is a slurpy in rakudo — it differs from `*@a` only in the
    /// single-argument rule — but mutsu's parser records it as a plain `@`
    /// parameter carrying `onearg`, so anything reasoning about arity has to ask
    /// for all three flags. Asking only about `slurpy` made multi dispatch treat
    /// `multi f($s, +@i)` as a fixed two-argument candidate, so `f("x", 1, 2)`
    /// found no candidate at all while the identical non-`multi` sub bound fine.
    pub fn is_variadic(&self) -> bool {
        self.slurpy || self.double_slurpy || self.onearg
    }

    /// Whether the parameter is declared `is NAME`.
    // Cost: O(t), t = traits.
    pub fn has_trait(&self, name: &str) -> bool {
        self.traits.iter().any(|t| t == name)
    }

    /// Whether a multi candidate with this parameter is preferred for an
    /// itemized argument: `@a is item`, `:%h is item`.
    // Cost: O(t), t = traits.
    pub fn prefers_item(&self) -> bool {
        self.name.starts_with(['@', '%']) && !self.is_variadic() && self.has_trait("item")
    }

    /// True when this parameter binds the CALLER's container rather than a value
    /// copy: an explicit `is raw` / `is rw`, or a plain **sigilless** parameter
    /// (`\p`), which Raku defines as implicitly raw.
    ///
    /// mutsu used to spell this as a bare `traits` scan, which left `\p` out of
    /// every container-aliasing gate: the method fast path
    /// (`vm_method_dispatch.rs`'s `has_rw_params`) skipped the binder entirely
    /// for a `\p` method, and the binder's own shared-cell branch
    /// (`binding_signature.rs`'s `rw_shared_cell_key`) never ran. `\p` was left
    /// with only the by-name `__mutsu_sigilless_alias::p` bookkeeping, which
    /// reconciles the caller through a one-shot VALUE writeback at return — so
    /// any binding that OUTLIVES the call (`$!s := p` stored in an attribute, a
    /// closure over `p`, a relay into a further raw parameter) never reached the
    /// caller's variable. `value/signature.rs`'s introspection already reported
    /// a sigilless parameter as `raw`; this is the same rule for the binder.
    ///
    /// Only the plain scalar form is implicitly raw. `|c` captures and
    /// `+a` / `*@a` slurpies also carry `sigilless`, but they bind a freshly
    /// built aggregate, not the caller's container.
    pub fn binds_caller_container(&self) -> bool {
        self.traits.iter().any(|t| t == "rw" || t == "raw")
            || (self.sigilless
                && !self.is_variadic()
                && !self.named
                && !self.is_invocant
                && self.sub_signature.is_none())
            || self.is_plain_capture()
    }

    /// Whether the parameter, omitted, binds the container its default names
    /// (`$t is raw = $d`, `\t = @a[0]`): a scalar `is raw` parameter, or a
    /// sigilless one.
    // Cost: O(t), t = traits.
    pub fn binds_default_container(&self) -> bool {
        self.binds_caller_container() && !self.name.starts_with(['@', '%', '&'])
    }

    /// The signature that takes the value of this named parameter apart, which
    /// an omitted argument takes as an empty one: that of `:%o (:$x = 5)`, or
    /// the trailing one of `:o(%p) (:$x = 5)`. The parts of an alias
    /// (`:o($p)`) name its variable.
    // Cost: O(1).
    pub fn omitted_parts(&self) -> Option<&[ParamDef]> {
        let parts = if self.named_alias {
            &self.outer_sub_signature
        } else {
            &self.sub_signature
        };
        parts.as_ref().map(|parts| &parts[..])
    }

    /// Whether the body writes elements of this plain positional parameter,
    /// so that a slice passed to it (`f(@a[1..*])`) must hold the containers
    /// of the caller's elements.
    // Cost: O(1).
    pub fn takes_element_containers(&self) -> bool {
        self.elems_exposed && !self.slurpy
    }

    /// A positional slurpy whose elements are the arguments' containers:
    /// `*@x is raw`, `+@x is raw`, and `+x`, which is raw by itself.
    // Cost: O(t), t = traits.
    pub fn collects_containers(&self) -> bool {
        self.is_variadic()
            && !self.name.starts_with('%')
            && (self.onearg && self.sigilless
                || self.traits.iter().any(|t| t == "rw" || t == "raw"))
    }

    /// A `$x is raw` with no other trait: it binds the argument's container
    /// when there is one, and the value itself otherwise.
    // Cost: O(1).
    pub fn is_raw_scalar(&self) -> bool {
        !self.sigilless
            && self.traits.len() == 1
            && self.traits[0] == "raw"
            && self
                .name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            && self.name != "_"
    }

    /// A positional `$x` or `$x is copy`, which binds the argument's value and
    /// never its container.
    // Cost: O(t), t = traits.
    pub fn binds_scalar_value(&self) -> bool {
        !self.binds_caller_container()
            && !self.is_variadic()
            && !self.named
            && !self.is_invocant
            && !self.is_does_target()
            && self.sub_signature.is_none()
            && !self.name.starts_with(['@', '%', '&'])
    }

    /// A bare `|c` capture parameter. It stores the caller's scalar containers
    /// (#11295), so like an `is rw` parameter it needs the call's exit-time
    /// writeback: a method that only forwards `|c` to an `is rw` parameter
    /// (`method new(|c) { self.bless!add: |c }`) must not skip it.
    pub fn is_plain_capture(&self) -> bool {
        self.slurpy
            && self.sigilless
            && !self.onearg
            && !self.double_slurpy
            && !self.named
            && !self.is_invocant
            && self.sub_signature.is_none()
    }

    /// Whether a loop or callback parameter is bound to the element's own
    /// container without requiring one: `-> \x`, `-> $x is raw`.
    // Cost: O(t), t = traits.
    pub fn aliases_element(&self) -> bool {
        self.sigilless
            || (!self.name.starts_with(['@', '%', '&']) && self.traits.iter().any(|t| t == "raw"))
    }

    pub fn is_capture_subsignature(&self) -> bool {
        self.sub_signature.is_some()
            && self.type_constraint.is_none()
            && self.literal_value.is_none()
            && self.slurpy
            && self.sigilless
    }

    /// Every external key a *named* parameter answers to, sigil- and
    /// colon-stripped. A named parameter may carry aliases, which the parser
    /// records as nested named entries in `sub_signature`: `:s(:$sort)` becomes
    /// `ParamDef { name: "s", named: true, sub_signature: [ParamDef { name:
    /// "sort", named: true }] }`, and the call may use either `:s(…)` or
    /// `:sort(…)`. Aliases nest arbitrarily deep (`:leaves(:rays(:$n))` is two
    /// levels: `leaves` aliasing `rays` aliasing `n`), so each alias's own
    /// `sub_signature` is walked in turn rather than stopping after one level
    /// — a `Graph::Star.new(n => 5, ...)` naming only the innermost alias
    /// otherwise never matched this parameter at all.
    ///
    /// Callers that match a named argument against a signature must consult all
    /// of them. Binding already did (`types/signature.rs`); multi-candidate
    /// matching did not, so `multi f($n, :s(:$sort) = False)` rejected
    /// `f(1, :sort(True))` with "No matching candidates" while the same
    /// signature on a plain `sub` accepted it (`Prime::Factor`'s `divisors`
    /// re-dispatches with `:sort($sort)`).
    ///
    /// Returns an empty vector for a non-named parameter.
    pub fn named_external_keys(&self) -> Vec<String> {
        if !self.named {
            return Vec::new();
        }
        let strip = |n: &str| named_param_external_key(n).to_string();
        let mut keys = vec![strip(&self.name)];
        if self.named_alias
            && let Some(aliases) = &self.sub_signature
        {
            for alias in aliases.iter().filter(|a| a.named && !a.slurpy) {
                keys.extend(alias.named_external_keys());
            }
        }
        keys
    }

    /// Whether `key` is one of [`Self::named_external_keys`], without building
    /// the list.
    // Cost: O(a), a = aliases of the parameter.
    pub fn answers_named_key(&self, key: &str) -> bool {
        if !self.named {
            return false;
        }
        if named_param_external_key(&self.name) == key {
            return true;
        }
        self.named_alias
            && self.sub_signature.as_ref().is_some_and(|aliases| {
                aliases
                    .iter()
                    .filter(|a| a.named && !a.slurpy)
                    .any(|a| a.answers_named_key(key))
            })
    }

    /// The spelling that carries this parameter's sigil.
    ///
    /// For an aliased named parameter (`:c(:&cb)` or `:c(&cb)`) the outer
    /// parameter is named for its external key (`c`, sigil-less) and the
    /// sigil lives on the alias, so a sigil-based check has to read the alias
    /// instead. Every other parameter answers with its own name.
    pub fn sigil_carrying_name(&self) -> &str {
        if self.named_alias
            && !self.name.starts_with(['$', '@', '%', '&'])
            && let Some(alias) = self
                .sub_signature
                .as_ref()
                .and_then(|aliases| aliases.iter().find(|a| !a.slurpy))
        {
            // A nested alias (`:fooo(:f(:@foo))`) carries it one level down.
            return alias.sigil_carrying_name();
        }
        &self.name
    }

    /// The variable an aliased named parameter binds: `:a(:b(:$x))` and
    /// `:a(:$x)` answer `$x`, `:a($)` the anonymous `$`. Every other
    /// parameter answers itself. Rakudo names this leaf in binding errors.
    // Cost: O(d), d = alias nesting depth.
    pub fn alias_leaf(&self) -> &ParamDef {
        if self.named_alias
            && !self.name.starts_with(['$', '@', '%', '&'])
            && let Some(alias) = self
                .sub_signature
                .as_ref()
                .and_then(|aliases| aliases.iter().find(|a| !a.slurpy))
        {
            return alias.alias_leaf();
        }
        self
    }

    /// Mark this param (and every nested sub-signature param) as belonging to
    /// a block, so an unpassed untyped optional seeds Mu instead of Any.
    pub fn mark_block_param(&mut self) {
        self.block_param = true;
        for nested in [&mut self.sub_signature, &mut self.outer_sub_signature]
            .into_iter()
            .flatten()
        {
            for pd in nested.iter_mut() {
                pd.mark_block_param();
            }
        }
        if let Some((code_defs, _)) = &mut self.code_signature {
            for pd in code_defs.iter_mut() {
                pd.mark_block_param();
            }
        }
    }
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct FunctionDef {
    pub package: Symbol,
    pub name: Symbol,
    pub params: std::sync::Arc<Vec<String>>,
    pub param_defs: std::sync::Arc<Vec<ParamDef>>,
    pub body: Vec<Stmt>,
    pub is_test_assertion: bool,
    /// Whether this routine carries Raku's `is hidden-from-backtrace` trait.
    #[serde(default)]
    pub is_hidden_from_backtrace: bool,
    #[serde(default)]
    pub is_cached: bool,
    pub is_rw: bool,
    pub is_raw: bool,
    /// Which declarator this routine was written with. `Method` / `Submethod`
    /// make the `&name` code reference report that type instead of `Sub`; it is
    /// how a `my method foo` keeps its declarator, and how an `our method` code
    /// reference has always reported one. Never `Block` -- a block is not a
    /// registered routine.
    ///
    /// (This was `is_method: bool`, which could not tell `submethod` from
    /// `method`, so every named `my submethod` registered as a plain `Sub`.)
    #[serde(default = "declarator_sub")]
    pub declarator: RoutineDeclarator,
    /// When true, this sub has an explicit empty signature `()` and should reject any arguments.
    pub empty_sig: bool,
    /// Whether the declaration body is a yada stub (`...`, `!!!`, or `???`).
    /// Compiled declaration plans provide this without a registration-time AST scan.
    #[serde(default)]
    pub is_stub: bool,
    /// Return type annotation (e.g., "Str", "Str(Numeric:D)", "Foo:D()")
    pub return_type: Option<String>,
    /// `is default` trait — this candidate is preferred when multi dispatch ties.
    pub is_default: bool,
    /// `is DEPRECATED` trait message: None = not deprecated, Some(msg) = deprecated.
    /// Empty string means "something else", non-empty is the custom replacement text.
    pub deprecated_message: Option<String>,
    /// The `Routine.prec` hash an operator's `is equiv/tighter/looser` or
    /// `is assoc` trait declared (the parser's `__prec` trait, see
    /// [`crate::op_prec`]). `None` when no trait declared one: `.prec` then
    /// answers the built-in operator's or the category default.
    #[serde(default)]
    pub op_prec: Option<crate::op_prec::OpPrec>,
    /// Source file this routine was declared in (None = the main script).
    /// Set at registration time from the interpreter's `?FILE` (which module
    /// loading scopes to the module path), so backtrace frames for module subs
    /// can report the module file (integration/error-reporting.t test 15).
    #[serde(default)]
    pub source_file: Option<String>,
    /// The declarator keyword's source line (`sub`/`method`/`token`/`rule`/...),
    /// mirroring `source_file` above. A `Sub`/`Method` already carries its line
    /// on its own compiled body (`CompiledCode::source_line`), so this field's
    /// primary consumer is a `token`/`rule` declaration, which has no compiled
    /// body at all by design (ADR-0009) and therefore nowhere else to keep it
    /// -- see `register_token_decl`. Also makes the sub/method path robust
    /// should `compiled` ever be `None`. `None` when the declaration site is
    /// not known (e.g. a synthetic/prelude definition).
    #[serde(default)]
    pub source_line: Option<i64>,
    /// Monotonic declaration/registration order, stamped by
    /// `runtime::resolution::next_decl_order()` at every registration site.
    /// Two tie-breaks read it, both matching Rakudo's "first declared wins":
    /// an equal-length Longest-Token-Match tie between proto `token`/`rule`
    /// candidates (`token pp:sym<**>` declared before `token pp:sym<m>`), and
    /// an equal-narrowness multi-dispatch tie (`multi f(:$a)` before
    /// `multi f(Str :$a)`). 0 only for defs built outside a registration path.
    #[serde(default)]
    pub decl_order: u64,
    /// How deep the scope that declares this `multi` candidate is nested in
    /// its compilation unit (0 for the unit's top level), as the parse
    /// stamped it (`compile_time_loader::PARSE_SCOPE_DEPTH_TRAIT`). The
    /// innermost declaring scope of a family's candidates anchors the family's
    /// `.wrap` chain (`wrap_tables::family_anchor`, #20983).
    #[serde(default)]
    pub scope_depth: u32,
    /// Whether this is a rule declared `multi token` (or `regex`, `rule`).
    /// Stamped when the rule is registered.
    #[serde(skip)]
    pub is_multi_rule: bool,
    /// The stamp the parse reserved for this candidate, on the scale of the
    /// program's parse (`compile_time_loader::reserve_decl_order`): its
    /// `decl_order` for a candidate of the program's top level, the
    /// `PARSE_SCOPE_ORDER_TRAIT` stamp for one of a nested scope. A nested
    /// scope's family leaves out the outer candidates the parse reached after
    /// the scope's first candidate (`wrap_tables::retain_derived_family`,
    /// #21049). `None` when the parse stamped nothing (an `EVAL`, a module).
    #[serde(default)]
    pub parse_order: Option<u64>,
    /// Bytecode body selected by the declaration plan that installed this
    /// candidate: the interpreter's `RoutineBody`, read through
    /// `compiled_lazy::RoutineBodySlot` (ADR-21905 D3). Temporary ADR-0019
    /// adapter; skipped by the AST/precomp format.
    #[serde(skip)]
    pub compiled: host_slot::HostSlot,
    /// The code VALUE this candidate stands for, when `Routine.add_dispatchee`
    /// added an anonymous or closure-carrying sub to a proto (#10929). The
    /// row takes part in candidate selection by its signature like any other;
    /// running it calls this value, so the candidate keeps its captured
    /// lexicals instead of resolving them against its caller. `None` for every
    /// declared routine.
    /// Read through `FunctionDefHostExt::dispatchee` (a host `Value`).
    #[serde(skip)]
    pub dispatchee_host: host_slot::HostSlot,
    /// Memoized [`Self::body_fingerprint`]. Derived state, so it is neither
    /// serialized nor part of the declaration; a deserialized or cloned def
    /// simply recomputes it on first use.
    #[serde(skip)]
    pub body_fp_cache: std::sync::OnceLock<u64>,
    /// Memoized [`RoutineBodyFacts`], filled by
    /// `Interpreter::routine_body_facts`. Derived state, like `body_fp_cache`.
    #[serde(skip)]
    pub body_facts_cache: std::sync::OnceLock<RoutineBodyFacts>,
    /// The readonly marks of the frame this declaration registered in, for a
    /// code value of a routine whose free variables belong to no running
    /// routine frame (#11070); see `Interpreter::capture_declaring_readonly_state`.
    /// `None` (synthetic defs, a deserialized def) records nothing.
    /// Read through `FunctionDefHostExt::captured_readonly`.
    #[serde(skip)]
    pub captured_readonly_host: host_slot::HostSlot,
    /// The role whose body declared this `token` / `rule` / `regex`, when it is
    /// registered in a class that composes the role: the rule's names are
    /// looked up in that role's body. Set at registration.
    #[serde(skip)]
    pub composed_role: Option<Symbol>,
    /// The routine's composition cell (ADR-11827): every code object rebuilt
    /// from this def shares it, so a `does` on one is seen by all.
    /// Read through `FunctionDefHostExt::routine_cell`; made on first use.
    #[serde(skip)]
    pub routine_host: host_slot::HostCell,
}

/// Properties of a routine body that the on-the-fly compilation gates ask about.
///
/// Each is a pure predicate over the body AST, and each used to be recomputed by
/// walking that AST at every gate evaluation. They are memoized together on the
/// def ([`FunctionDef::body_facts_cache`]): one walk more on first touch is
/// negligible next to the
/// compile the gates decide whether to perform.
#[derive(Debug, Clone, Copy, bincode::Encode, bincode::Decode)]
pub struct RoutineBodyFacts {
    /// The body contains a construct whose semantics the standalone-compiled
    /// form would not preserve (a type declaration, a `start` block, ...).
    pub needs_interpreter: bool,
    /// The body declares a `state` variable somewhere.
    pub declares_state: bool,
    /// The body contains an explicit `return-rw` call somewhere. Such a
    /// routine hands its caller a container even without the `is rw` trait
    /// (`sub f() { return-rw $v }; f() = 5` writes `$v` in Rakudo), so the
    /// lvalue-assignment machinery treats it as rw-capable (ADR-0059).
    pub uses_return_rw: bool,
    /// The routine's implicit result is a decontainerized value its caller
    /// sinks (#11537; `routine_scans::result_is_decontainerized`). Says
    /// nothing about the `is rw`/`is raw` traits, which the caller checks.
    pub result_is_decontainerized: bool,
    /// The body's result is the value of a plain call, so an `is raw` routine
    /// hands back a fresh object rather than a container (#16331;
    /// `result_decont::raw_result_is_fresh_call`).
    pub result_is_fresh_call: bool,
    /// Line-insensitive identity of the declaration (params, param_defs, body
    /// with top-level `SetLine` markers stripped) — the redeclaration
    /// comparison keys on it. Carried here so a plan-derived def keeps its
    /// identity after `legacy_body` is dropped (ADR-0019 C6e-3).
    pub registration_identity: u64,
}

impl FunctionDef {
    /// Structural identity of this routine: the fingerprint of its signature and
    /// body. Multi-candidate identity, `state`-variable scoping, wrap chains,
    /// `MAIN` candidate dedup, and redeclaration checks all key on it.
    ///
    /// Computed once per def and cached inline. The underlying hash walks the
    /// whole body AST, which profiled as a large share of multi/method
    /// redispatch; two side caches (`func_def_fp_cache`, keyed on the def's `Arc`
    /// pointer) existed only to avoid that, and this field replaces them with
    /// state that cannot go stale or miss.
    pub fn body_fingerprint(&self) -> u64 {
        *self
            .body_fp_cache
            .get_or_init(|| function_body_fingerprint(&self.params, &self.param_defs, &self.body))
    }
}

#[cfg(test)]
mod fingerprint_tests;

/// Structural identity of a routine declaration: its parameter names,
/// parameter definitions and body, hashed through the derived [`Hash`] impls
/// on the AST.
///
/// # Contract
///
/// This is an *identity* fingerprint — "were these two declarations parsed from
/// the same source shape" — not a value hash. Two properties it must keep, and
/// which the derived impls give for free:
///
/// - **Structure only.** No addresses and no per-object ids, so two separately
///   parsed copies of one source fingerprint equal. (`Symbol` hashes its
///   interning id, which is a pure function of the symbol's text within a
///   process; fingerprints are only ever compared in-process — none of them is
///   serialized, `FunctionDef::body_fp_cache` included.)
/// - **Line sensitivity.** This one hashes `Stmt::SetLine` markers like any
///   other statement; [`registration_identity_fingerprint`] deliberately does
///   not.
///
/// This used to stream a `Debug` rendering of the whole AST into the hasher,
/// which made `core::fmt` (`DebugStruct::field`, `DebugSet::entry`,
/// `format_inner`) the dominant cost of every routine the compiler touched —
/// 78.6% of one Cro HTTP/2 DATA frame at its worst. Hashing structurally pays
/// none of that machinery.
pub fn function_body_fingerprint(params: &[String], param_defs: &[ParamDef], body: &[Stmt]) -> u64 {
    // Stable across processes (symbols hash by name): the fingerprint names
    // compiled routines, and the compiled-bytecode cache carries those names
    // into another process (ADR-11756 §2.3). Sequence lengths are hashed, so
    // the three fields cannot run into each other.
    stable_hash::stable_hash(&(params, param_defs, body))
}

/// Line-insensitive identity of a routine declaration for redeclaration
/// comparison: params, param_defs, and the body with top-level `SetLine`
/// markers stripped, hashed structurally. Identical redeclarations that
/// differ only in source line compare equal. Distinct from
/// [`function_body_fingerprint`], which hashes `SetLine` markers too (it is a
/// structural identity, not a redeclaration identity).
pub fn registration_identity_fingerprint(
    params: &[String],
    param_defs: &[ParamDef],
    body: &[Stmt],
) -> u64 {
    let mut hasher = DefaultHasher::new();
    stable_hash::stable_hash_into(&(params, param_defs), &mut hasher);
    let kept = || body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
    // Stand in for the length prefix a slice hash would have written, so a
    // body cannot collide with a longer one whose extra statements hash empty.
    kept().count().hash(&mut hasher);
    for stmt in kept() {
        stable_hash::stable_hash_into(stmt, &mut hasher);
    }
    hasher.finish()
}

/// Identity fingerprint of a sub *declaration* for idempotent re-registration.
///
/// Two executions of the same `RegisterSub` site install structurally identical
/// declarations; this fingerprint lets the registrar recognize that in O(1) and
/// skip re-deriving the `FunctionDef`. It extends `function_body_fingerprint`
/// with the return type and the flags that distinguish otherwise same-bodied
/// declarations (`multi`/`is rw`/`is raw`), so a genuine change is never mistaken
/// for a no-op. The name and package are *not* hashed: they are the registry key
/// the fingerprint is compared under, so they are already known to match.
pub fn sub_registration_fingerprint(
    params: &[String],
    param_defs: &[ParamDef],
    body: &[Stmt],
    return_type: Option<&String>,
    multi: bool,
    is_rw: bool,
    is_raw: bool,
) -> u64 {
    sub_registration_fingerprint_from(
        function_body_fingerprint(params, param_defs, body),
        return_type,
        multi,
        is_rw,
        is_raw,
    )
}

/// [`sub_registration_fingerprint`] for a caller that already holds the
/// declaration's [`function_body_fingerprint`], so the body is not hashed a
/// second time.
// Cost: O(r), r = return-type spelling length.
pub fn sub_registration_fingerprint_from(
    body_fingerprint: u64,
    return_type: Option<&String>,
    multi: bool,
    is_rw: bool,
    is_raw: bool,
) -> u64 {
    let mut hasher = DefaultHasher::new();
    body_fingerprint.hash(&mut hasher);
    return_type.hash(&mut hasher);
    multi.hash(&mut hasher);
    is_rw.hash(&mut hasher);
    is_raw.hash(&mut hasher);
    hasher.finish()
}

/// Hands out the source-order index stored in [`Stmt::Phaser::end_index`].
///
/// The parser is a strictly left-to-right recursive descent, so calling this
/// as each `END` node is built numbers a compunit's ENDs in exactly the order
/// rakudo's compiler would install them — including the ones nested inside a
/// block, a sub, or a method, which is what a source-*line* key could not
/// distinguish when several shared one physical line.
///
/// The counter is process-global and never reset: only the relative order of
/// one compunit's indices matters, and never reusing a value means an index
/// identifies one parsed `END` node uniquely, so a module's or an `EVAL`'s
/// node can never be mistaken for a main-compunit slot.
pub fn next_end_phaser_index() -> u32 {
    static NEXT: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);
    NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
}

/// What an attribute's `is built` trait says (`has $.x is built(...)`).
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum BuiltTrait {
    /// `is built(False)`: `.new` leaves the attribute alone.
    No,
    /// `is built`: `.new` initializes it from the named argument.
    Yes,
    /// `is built(:bind)`: `.new` binds the named argument to it.
    Bind,
}

impl BuiltTrait {
    /// Whether `.new` initializes the attribute from a named argument.
    // Cost: O(1).
    pub fn is_built(self) -> bool {
        self != Self::No
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum PhaserKind {
    Begin,
    Check,
    Init,
    End,
    Enter,
    Leave,
    Keep,
    Undo,
    First,
    Next,
    Last,
    Pre,
    Post,
    Quit,
    Close,
}

/// The phasers of `body` that its block keeps in its phaser table, as
/// written; `None` when it has none.
// Cost: O(s), s = the top-level statements, plus the clone of the phasers.
pub fn block_phaser_stmts(body: &[Stmt]) -> Option<std::sync::Arc<Vec<Stmt>>> {
    let kept: Vec<Stmt> = body
        .iter()
        .filter(|stmt| matches!(stmt, Stmt::Phaser { kind, .. } if kind.is_kept_by_block()))
        .cloned()
        .collect();
    (!kept.is_empty()).then(|| std::sync::Arc::new(kept))
}

impl PhaserKind {
    /// Whether a block keeps a phaser of this kind in its phaser table: the
    /// compile-time ones (`BEGIN`, `CHECK`, `INIT`, `END`) are not.
    // Cost: O(1).
    pub fn is_kept_by_block(&self) -> bool {
        !matches!(self, Self::Begin | Self::Check | Self::Init | Self::End)
    }

    /// Whether a placeholder in a phaser of this kind written over a bare
    /// statement (`LEAVE say $^a`) is a parameter of the block around it. A
    /// phaser's own block takes none, and a `FIRST` or `QUIT` refuses it in
    /// both forms.
    // Cost: O(1).
    pub fn shares_parameters(&self, bare: bool) -> bool {
        bare && matches!(
            self,
            Self::Enter
                | Self::Leave
                | Self::Keep
                | Self::Undo
                | Self::Next
                | Self::Last
                | Self::Pre
                | Self::Post
        )
    }

    /// Whether `name` is a phaser's keyword (`BEGIN`, `INIT`, `CLOSE`, ...):
    /// in call form (`BEGIN(1)`) it is a routine call, not the phaser.
    // Cost: O(1).
    pub fn is_phaser_keyword(name: &str) -> bool {
        matches!(
            name,
            "BEGIN"
                | "CHECK"
                | "INIT"
                | "END"
                | "ENTER"
                | "LEAVE"
                | "KEEP"
                | "UNDO"
                | "FIRST"
                | "NEXT"
                | "LAST"
                | "PRE"
                | "POST"
                | "QUIT"
                | "CLOSE"
        )
    }
}

/// Which routine declarator a multi-parameter closure literal was written
/// with, as recorded by the parser on [`Expr::AnonSubParams`].
///
/// raku models these with different nodes (`RakuAST::PointyBlock`,
/// `RakuAST::Sub`, `RakuAST::Method`, `RakuAST::Submethod`) and gives them
/// different runtime types, so the spelling has to survive parsing rather than
/// being guessed later. It is not cosmetic: `Block` is not a `return` boundary
/// and types its parameters `Mu`, while all three routine spellings are and
/// type them `Any`. A new construction site must record what the source
/// actually wrote.
fn declarator_sub() -> RoutineDeclarator {
    RoutineDeclarator::Sub
}

#[derive(
    Debug,
    Clone,
    Copy,
    Default,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum RoutineDeclarator {
    /// A placeholder block (`{ $^a }`) or a compiler/runtime closure.
    Block,
    /// `sub ($x) { }`, `anon Str sub { }`, one candidate of an anonymous
    /// `multi sub`.
    #[default]
    Sub,
    /// A `method (...) { }` literal, including its `anon` and `my` spellings.
    Method,
    /// A `submethod (...) { }` literal, including its `anon` and `my`
    /// spellings.
    Submethod,
    /// An explicitly written `->` / `<->` block. Keep its signature distinct
    /// from the implicit @_/%_ parameters of a bare placeholder block.
    PointyBlock,
}

impl RoutineDeclarator {
    /// True for every spelling that declares a `Routine` — the compile path
    /// that makes `return` a boundary and gives parameters an `Any` nominal
    /// type.
    pub fn is_routine(self) -> bool {
        !matches!(
            self,
            RoutineDeclarator::Block | RoutineDeclarator::PointyBlock
        )
    }

    /// The `__mutsu_callable_type` this declarator installs, which is what
    /// `.^name` / `.WHAT` report (see `value::types_isa`). `None` for the two
    /// spellings whose compile path already produces the right type.
    pub fn callable_type(self) -> Option<&'static str> {
        match self {
            RoutineDeclarator::Method => Some("Method"),
            RoutineDeclarator::Submethod => Some("Submethod"),
            RoutineDeclarator::Block | RoutineDeclarator::PointyBlock | RoutineDeclarator::Sub => {
                None
            }
        }
    }
}

/// Marks the pooled copy of a `multi` declaration that a `multi` term in
/// expression position evaluates to (`my $t := multi foo(...) { ... }`): the
/// closure built from it is that candidate, so it answers `.multi` True and
/// `.dispatcher` with the multi it joined.
/// Marks the copy of a lexical type's declaration that runs ahead of its scope,
/// for the user's traits: the declaration in place keeps the type it made.
pub const DECLARED_EARLY_MARKER: &str = "__declared_early";
pub const MULTI_CANDIDATE_VALUE_MARKER: &str = "__multi_candidate_value";
/// Which registration a declaration plan is built for, as the compiler knows
/// it when it lowers the declaration: the plan carries the answer, the
/// declaration's own traits stay what the source wrote.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash, bincode::Encode, bincode::Decode)]
pub struct DeclPass {
    /// The hoist-pass copy of a declaration (a stripped early registration;
    /// the in-sequence one validates and resolves for real). A type shell is
    /// the declaration-only forward reference of a class or role.
    pub hoisted: bool,
    /// A type shell of a declaration nested in code (`Stmt::NestedTypeShells`),
    /// the compile-time composition; implies `hoisted`.
    pub hoisted_nested: bool,
    /// A `hoisted_nested` shell that registers in the scope that declares the
    /// type, as it is entered: its methods close over that frame.
    pub at_entry: bool,
    /// A declaration in the body of a routine or closure (the hoist pass and
    /// the in-sequence registration both say so): it shadows an outer routine
    /// of the same name instead of redeclaring it.
    pub lexical_hoist: bool,
    /// A routine declaration the compiler found in a lexical scope nested in
    /// its unit's or routine's own (an `if` body, a bare block): registering
    /// it may shadow an outer `&name` binding instead of redeclaring it
    /// (#13855).
    pub nested_scope: bool,
    /// The scope's entry registered this same declaration already
    /// (`hoist_sub_decls`): the declaration in its place is that routine, not
    /// a new clone of it.
    pub entered: bool,
    /// The declarator a `my method` / `my submethod` declaration lowered to a
    /// routine plan was written with (`Sub` for every ordinary routine).
    pub declarator: RoutineDeclarator,
    /// The site fingerprint the hoist pass registered this same declaration
    /// under, set on the source-order plan when the two differ: the source
    /// order resolves a `constant` type alias the hoist pass could not see
    /// yet, which changes the parameter types the fingerprint hashes. The
    /// source-order registration then still knows the `&name` the hoisted run
    /// installed is its own, not a redeclaration (#21926).
    pub hoisted_twin: Option<u64>,
    /// The structural body fingerprint of that hoisted twin
    /// (`CompiledRoutineMetadata::body_fingerprint`), which hashes the
    /// unresolved parameter types too: it identifies the twin a `multi`
    /// candidate's source-order registration retires.
    pub hoisted_twin_body: Option<u64>,
}

/// The source spelling of an [`Expr::Hash`] literal.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum HashSpelling {
    /// `{a => 1}`, `{}`: raku's `Circumfix::HashComposer`. Also the spelling
    /// of a hash literal the parser or compiler synthesizes.
    Composer,
    /// `%(a => 1)`, `%()`: raku's `Contextualizer::Hash`.
    Contextualizer,
}

/// The source form of an [`Expr::Binary`] (see its `form` field).
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
pub enum BinaryForm {
    /// An ordinary infix: `a OP b`, `a => b`.
    #[default]
    Infix,
    /// `:a(EXPR)`: raku's `ColonPair::Value`, over the parenthesized value.
    ColonPairValue,
    /// `:a<x>`, `:a[1]`, `:a«x»`: raku's `ColonPair::Value` over the bracketed
    /// value itself, with no parentheses around it.
    ColonPairBracketed,
    /// `:a`: raku's `ColonPair::True`.
    ColonPairTrue,
    /// `:!a`: raku's `ColonPair::False`.
    ColonPairFalse,
    /// `:$a` / `:@a` / `:%a` / `:&a`: raku's `ColonPair::Variable`.
    ColonPairVariable,
    /// `:7a`: raku's `ColonPair::Number`.
    ColonPairNumber,
    /// `^EXPR`, the prefix spelling of the range `0 ..^ EXPR`.
    CaretPrefix,
    /// `"a" => 1`: a fat arrow whose key is a quoted string, which rakudo keeps
    /// as an `ApplyInfix` over a `QuotedString` (a bare `a => 1` is a
    /// `FatArrow`). Spelled like [`BinaryForm::Infix`] everywhere else.
    QuotedKey,
    /// `a xor b`, the loose spelling of `a ^^ b`, whose operator it shares.
    LooseXor,
    /// The `%h does R` of `my %h does R = init`: the declaration's own
    /// initializer assignment follows, so the role's `STORE` receives it with
    /// `:INITIALIZE`. Spelled like [`BinaryForm::Infix`] everywhere else.
    DoesDeclInit,
    /// The right operand of `X does R :value(V)` / `X but R :value(V)`, as
    /// `R => V`: the role and the value its one attribute starts with, the
    /// `:value` adverb rakudo's `infix:<does>` / `infix:<but>` take (#20550).
    /// Only ever the right operand of a `does`/`but` binary.
    MixinValue,
    /// `a S.. b`: a range under rakudo's `S` (sequential) metaoperator. It
    /// runs as the bare range, but, being a metaoperator, primes a bare `*`
    /// operand into a `WhateverCode` (`(1 S.. *)(3)` is `1..3`), which the
    /// bare range does not.
    Sequential,
    /// `$x²`: the exponent is an `Int`, so that a native `$x` widens where
    /// `$x ** 2` wraps.
    Superscript,
    /// The comparison under the `!` of a negated link that continues a chain
    /// with a set relation in it (`1 ∈ (1, 2) !== 3`). It tells the link from
    /// the negation of the whole chain, which `unless` builds
    /// ([`crate::chain_compare::set_relations`]).
    NegatedLink,
}

/// The brackets of an associative [`Expr::Index`] (see its `spelling` field).
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
pub enum IndexSpelling {
    /// `{...}`, or `[...]` for a positional index.
    #[default]
    Subscript,
    /// `.[...]` on a bareword (`Array.[0]`): it reads an element, where
    /// `Array[Int]` parameterizes a type.
    DottedBareword,
    /// `<...>`: a literal word-list key.
    Angle,
    /// `.{...}` / `.[...]` on the topic: raku's `Term::TopicCall` over the
    /// subscript, not an `ApplyPostfix` on `$_`.
    TopicSubscript,
    /// `.<...>` on the topic: `Term::TopicCall` over a `LiteralHashIndex`.
    TopicAngle,
    /// Semicolon-separated dimensions on an indexed bind. The parser normally
    /// represents these as `MultiDimIndex`; the bind execution path flattens
    /// dimensions into `IndexAssign.index`, so retain the separator here for
    /// RakuAST conversion. Used only by `IndexAssign`.
    SemicolonDimensions,
    /// The parentheses of `(%h<k>) = v`: the assignment writes the container
    /// that the subscript answers, where `%h<k> = v` calls `ASSIGN-KEY`. Used
    /// only by `IndexAssign`.
    Grouped,
}

/// Which contextualizer an [`Expr::Contextualizer`] spells.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ContextKind {
    /// `$(...)`: raku's `Contextualizer::Item`.
    Item,
    /// `@(...)`: raku's `Contextualizer::List`.
    List,
    /// `%(...)` with non-pair contents: raku's `Contextualizer::Hash`.
    Hash,
    /// `{ a => 1, %h }`, a hash composer with a non-pair element: raku's
    /// `Circumfix::HashComposer` over the comma list of its elements. It
    /// hashes the list as `%(...)` does (#18079).
    HashComposer,
}

impl Expr {
    /// Whether this is a core type's name the parser reads as a literal
    /// (`Any`).
    // Cost: O(1).
    pub fn is_type_literal(&self) -> bool {
        let value = match self {
            Expr::Literal(value) | Expr::ShadowableTermKeyword { value, .. } => value,
            _ => return false,
        };
        matches!(value.view(), LitView::Package(_))
    }

    /// `target<>`. `Int<>` is the type itself, where `Int[]` gives the type
    /// arguments, so a name is grouped: a tree without spellings tells the
    /// two apart by that.
    // Cost: O(1).
    pub fn zen_angle(target: Expr) -> Expr {
        let names_type = matches!(
            target.peel_spelled(),
            Expr::BareWord(_) | Expr::Literal(_) | Expr::ShadowableTermKeyword { .. }
        );
        Expr::ZenSlice(Box::new(if names_type {
            Expr::Grouped(Box::new(target))
        } else {
            target
        }))
    }

    /// A priming-scope marker with no recorded source.
    pub fn curry(body: Expr) -> Expr {
        Expr::WhateverCurry(Box::new(body), None)
    }

    /// A [`Expr::Contextualizer`] as the `.item` / `.list` / `.hash` call it
    /// compiles to, for the assignment paths that decide on the call's shape.
    pub fn contextualizer_call(self) -> Expr {
        match self {
            Expr::Contextualizer { kind, inner } => Expr::MethodCall {
                target: inner,
                name: Symbol::intern(kind.method()),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            },
            other => other,
        }
    }
}

impl ContextKind {
    /// The method the compiler lowers the contextualizer to.
    pub fn method(self) -> &'static str {
        match self {
            Self::Item => "item",
            Self::List => "list",
            Self::Hash | Self::HashComposer => "hash",
        }
    }
}

/// The per-match replacement of an assignment-form substitution
/// (`Expr::Subst::replacement_thunk`).
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SubstThunk {
    /// What each match is replaced by, evaluated with `$/` bound to it: the
    /// written EXPR of `s[pat] = EXPR`, or `$/ OP EXPR` for `s[pat] OP= EXPR`.
    pub expr: Expr,
    /// The `OP` of `s[pat] OP= EXPR` as written (`+`, `x`, `~`, a user
    /// operator's name); `None` for a plain `=`. What the RakuAST boundary
    /// shows as `MetaInfix::Assign(Infix(OP))`.
    pub infix: Option<Box<str>>,
    /// Whether the plain `=` is an item assignment, decided from the
    /// enclosing expression's `$*LEFTSIGIL` (`crate::ast::left_sigil`): what
    /// the RakuAST boundary shows as `Assignment.new(:item)`. Execution does
    /// not read it.
    #[serde(default)]
    pub item: bool,
}

impl SubstThunk {
    /// The thunk of a parsed `s[pat] = EXPR`; the enclosing expression's
    /// parse decides `item` ([`left_sigil::mark_substitutions`]).
    // Cost: O(1).
    pub fn assign(expr: Expr) -> Self {
        Self {
            expr,
            infix: None,
            item: false,
        }
    }
}

/// Where a substitution starts: the `:c(N)` / `:continue(N)` or `:p(N)` /
/// `:pos(N)` argument (`Expr::Subst::start`). `anchored` is `:pos`, which
/// requires the first match to start exactly there (#18892).
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SubstStart {
    pub expr: Expr,
    pub anchored: bool,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
#[allow(clippy::enum_variant_names, dead_code)]
pub enum Expr {
    /// An expression the parser built in its RakuAST shape, kept only by a
    /// parse whose tree the RakuAST conversion reads (ADR-10723 Stage 2,
    /// [`parsed`]). Every other parse lowers it where it is built, so the
    /// compiler never sees one.
    Ast(Box<parsed::ParsedExpr>),
    /// The value an indexed bind (`@a[i] := v`, `%h<k> := v`) stores through
    /// [`Expr::IndexAssign`]: the bound right-hand side, marked so the compiler
    /// takes bind (not assign) semantics. The source-variable metadata the VM
    /// needs is derived from the right-hand side when it is compiled.
    IndexBindValue(Box<Expr>),
    /// The `.=` metaop on the topic (`$_ .= meth`, `.=meth`): the method call
    /// whose result is assigned back to `$_` (`OpCode::TopicDotAssign`), which
    /// can reassign a read-only whole-container topic (`given @a { .=uc }`,
    /// writing through to `@a`) while a plain `$_ = ...` keeps throwing
    /// X::Assignment::RO.
    TopicDotAssign(Box<Expr>),
    /// The current pointy `given`/`with` topic used by its synthetic binding.
    GivenPointyTopic,
    Literal(Literal),
    /// A runtime value the interpreter put into a tree it built or rewrote
    /// (ADR-21905 D2): a closure, an instance, a method object, or a value
    /// computed at run time. The parser never creates one. The compiler
    /// emits it as a constant, exactly like a [`Expr::Literal`].
    Host(HostValue),
    /// A CORE term keyword (`True`, `False`, `Nil`, `Empty`, `Any`) parsed in a
    /// compunit that `use`d a module whose exports are computed by a run-time
    /// `sub EXPORT` hook, so the keyword's binding may be shadowed by whatever
    /// that hook installs (#9047).
    ///
    /// In Raku these are ordinary CORE-scope lexicals, not syntax, and an
    /// import that brings in a same-named symbol legitimately shadows them for
    /// the rest of the importing file — `Logic::Ternary` replaces all three of
    /// `True`/`Unknown`/`False` with three-valued-logic objects that way. mutsu
    /// folds them to `Literal` at parse time, which no run-time import can
    /// reach, so in a tainted compunit the parser emits this instead: the
    /// compiler keeps the folded `value` as the fallback and the VM prefers an
    /// `EXPORT`-installed binding of `name` when one exists. Outside such a
    /// compunit — everywhere else in the language — the constant folding is
    /// untouched.
    ShadowableTermKeyword {
        name: crate::symbol::Symbol,
        value: Literal,
    },
    /// A bare, paren-less, argument-less use of an imported routine's name
    /// (`t;`, `t.hi`) parsed in a compunit that `use`d a module exporting
    /// through a run-time `sub EXPORT` hook (#9339).
    ///
    /// The static module scan learns `t` is a routine from a tag-exported
    /// `sub t is export(:t)` and so parses `t` as a zero-arg call, but the
    /// hook may install a sigilless TERM of the same name — and in Raku a
    /// bare `t` names that term (only `t()` calls the routine). Which names
    /// the hook installs is not knowable at parse time, so the choice is
    /// deferred to the VM: an `EXPORT`-installed `name` wins, otherwise `call`
    /// runs. Never emitted outside such a compunit.
    ExportTermOrCall {
        name: crate::symbol::Symbol,
        call: Box<Expr>,
    },
    /// A parser-created static regex with its source-level tree retained for
    /// RakuAST conversion. Execution still consumes `value` until the shared
    /// tree's lowering covers the whole regex grammar (ADR-0088).
    RegexLiteral {
        value: regex_lit::RegexLit,
        tree: crate::regex_tree::RegexTree,
    },
    /// A literal whose original source text differs from the canonical
    /// stringification of its value (e.g. `0xFF` → `Int(255)`, `1.5e0` → a
    /// rounded `Num`, `∞` → `Inf`). The compiler treats this as fully
    /// transparent — identical to `Literal(value)` — but the sink-context
    /// warning analysis uses `source` so the "Useless use of ..." message
    /// preserves the format the user actually wrote.
    LiteralSrc(Literal, Box<str>),
    /// Marks a parenthesized expression so the compiler can distinguish
    /// `(1|2)|3` (grouped) from `1|2|3` (list-associative chain).
    /// The compiler treats this as transparent — it simply compiles the
    /// inner expression — but the chain-flattener stops at Grouped
    /// boundaries to prevent incorrect junction flattening.
    Grouped(Box<Expr>),
    /// A term and the way it was spelled, for RakuAST (ADR-12199). Only a
    /// parse that was asked to keep spellings builds it (see [`spelled`]), so
    /// the compiler, the precompilation cache and the analyses never see it.
    Spelled(Box<spelled::Spelled>),
    Whatever,
    /// A `*` that participates in Whatever-priming (an "argument" `*`, in
    /// Rakudo's `WhateverCode::Argument` terminology), as opposed to a bare
    /// `Expr::Whatever` *value*. Not yet produced by the parser (ADR-0033
    /// Phase 1 is a behaviour-preserving deferral only); `should_wrap_whatevercode`
    /// /`contains_whatever` still decide priming the same way they always have.
    /// Phase 2/4 will start emitting this from the leaf-splitting rule in
    /// ADR-0033 §1 and give it real RakuAST/compiler semantics.
    WhateverArg,
    HyperWhatever,
    BareWord(String),
    /// A function call that the parser resolved to a user-declared or imported
    /// routine shadowing a builtin call. This parse-time resolution must
    /// survive until compilation because the parser's lexical scope stack no
    /// longer exists when the compiler runs.
    UserRoutineCall {
        name: Symbol,
        args: Vec<Expr>,
        /// Whether source omitted parentheses around the arguments.
        listop: bool,
    },
    StringInterpolation(Vec<Expr>),
    /// Deferred heredoc interpolation: stores raw content to be interpolated
    /// at compile time in the scope where the AST node appears, not where
    /// the qq:to declaration was parsed. This is needed because Raku resolves
    /// heredoc body variables in the scope of the terminator, not the declaration.
    ///
    /// The second field counts the enclosing blocks that close on the heredoc
    /// marker's own physical line (unbalanced `}` in the text after the marker,
    /// before the body is spliced in), ahead of the body. A `my` local of such
    /// a block is out of scope where the body is written, which the heredoc
    /// body name checks report (`parser::outer_redecl::heredoc`, #19284); with
    /// none, every enclosing block stays open through the whole heredoc.
    ///
    /// The third field is the body as code, read where the heredoc starts:
    /// what the scope there declares (operators, a pragma, its package) is
    /// gone by the time the content is read later. `None` for a body that does
    /// not parse, which is reported where it compiles.
    HeredocInterpolation(String, u32, Option<Box<Expr>>),
    Var(String),
    CaptureVar(String),
    ArrayVar(String),
    HashVar(String),
    CodeVar(String),
    EnvIndex(String),
    /// m/pattern/ — match against $_ and return the result
    MatchRegex(regex_lit::RegexLit),
    /// A parser-created static m/pattern/ with its source-level tree retained
    /// for RakuAST conversion. Execution remains the existing match opcode.
    MatchRegexTree {
        value: regex_lit::RegexLit,
        tree: crate::regex_tree::RegexTree,
    },
    /// `m:pos(EXPR)/pattern/` / `m:continue(EXPR)/pattern/` (and the `:p`/`:c`
    /// spellings) whose adverb argument is not a compile-time-literal offset
    /// (e.g. `m:p($!pos)/.../`). Unlike `MatchRegex`, the base `value` is
    /// patched with a freshly-evaluated `pos`/`continue` position at every
    /// match, since a plain `Value` constant cannot carry a live expression.
    MatchRegexDynamicAdverbs {
        value: regex_lit::RegexLit,
        pos_expr: Option<Box<Expr>>,
        continue_expr: Option<Box<Expr>>,
        /// The `:nth` argument (`m:nth($n)/.../`, `m:2nd/.../`), evaluated at
        /// every match and patched onto `value`.
        nth_expr: Option<Box<Expr>>,
        /// The `:x` argument (`m:x(1..2)/.../`), likewise.
        x_expr: Option<Box<Expr>>,
    },
    Subst {
        pattern: String,
        replacement: String,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        /// The `:nth` adverb's argument (`:nth(1,3)`, `:2nd`, `:nth($n)`,
        /// `:nth(*-1)`), an expression evaluated where the substitution runs.
        /// `None` when `:nth` is absent.
        nth: Option<Box<Expr>>,
        /// The `:x` adverb's argument (`:x(3)`, `:x(1..3)`, `:x($n)`), an
        /// expression evaluated where the substitution runs. `None` when `:x`
        /// is absent.
        x: Option<Box<Expr>>,
        /// The `:c` / `:pos` argument, evaluated where the substitution runs;
        /// `None` when neither is written.
        start: Option<Box<SubstStart>>,
        /// The RHS of an assignment-form substitution (`s[pat] = EXPR`,
        /// `S[pat] = EXPR`), parsed in the enclosing scope. It is a thunk, not
        /// a Block: it is evaluated per match with `$/` bound to that match, a
        /// placeholder or an anonymous `state` (`$++`) in it belongs to the
        /// enclosing block, and `replacement` is empty. `None` for the quote
        /// forms (`s/pat/repl/`), whose `replacement` is a `qq` source.
        /// `s[pat] OP= EXPR` carries the per-match `$/ OP EXPR` here too, with
        /// the written `OP` beside it ([`SubstThunk::infix`]).
        replacement_thunk: Option<Box<SubstThunk>>,
        /// The pattern as a source tree, with the adverbs as written in
        /// `tree.adverbs` (their spelling and order, arguments included): what
        /// the RakuAST boundary shows. Execution reads the fields above, never
        /// this; `None` when the pattern has no source tree.
        tree: Option<Box<crate::regex_tree::RegexTree>>,
    },
    NonDestructiveSubst {
        pattern: String,
        replacement: String,
        samecase: bool,
        sigspace: bool,
        samemark: bool,
        samespace: bool,
        global: bool,
        /// The `:nth` adverb's argument (`:nth(1,3)`, `:2nd`, `:nth($n)`,
        /// `:nth(*-1)`), an expression evaluated where the substitution runs.
        /// `None` when `:nth` is absent.
        nth: Option<Box<Expr>>,
        /// The `:x` adverb's argument (`:x(3)`, `:x(1..3)`, `:x($n)`), an
        /// expression evaluated where the substitution runs. `None` when `:x`
        /// is absent.
        x: Option<Box<Expr>>,
        /// The `:c` / `:pos` argument, evaluated where the substitution runs;
        /// `None` when neither is written.
        start: Option<Box<SubstStart>>,
        /// The RHS of an assignment-form substitution (`s[pat] = EXPR`,
        /// `S[pat] = EXPR`), parsed in the enclosing scope. It is a thunk, not
        /// a Block: it is evaluated per match with `$/` bound to that match, a
        /// placeholder or an anonymous `state` (`$++`) in it belongs to the
        /// enclosing block, and `replacement` is empty. `None` for the quote
        /// forms (`s/pat/repl/`), whose `replacement` is a `qq` source.
        replacement_thunk: Option<Box<SubstThunk>>,
        /// See [`Expr::Subst::tree`](Expr::Subst).
        tree: Option<Box<crate::regex_tree::RegexTree>>,
    },
    Transliterate {
        from: String,
        to: String,
        delete: bool,
        complement: bool,
        squash: bool,
        non_destructive: bool,
        /// The adverbs as written, in order (`d`, `delete`, `c`, ...): what the
        /// RakuAST boundary shows. Execution reads the flags above.
        adverbs: Vec<String>,
    },
    /// `$(...)`, `@(...)`, `%(...)`: a contextualizer. It compiles exactly as
    /// the `.item` / `.list` / `.hash` call on `inner` that rakudo lowers it
    /// to, but is its own node so a user-written `.list` call still renders as
    /// a call across the RakuAST boundary. `inner` is the parenthesized
    /// expression (`Grouped`), or the nested contextualizer of `$@(...)`.
    Contextualizer {
        kind: ContextKind,
        inner: Box<Expr>,
    },
    MethodCall {
        target: Box<Expr>,
        name: Symbol,
        args: Vec<Expr>,
        modifier: Option<char>,
        /// True when the method name was quoted (e.g. `."DEFINITE"()`),
        /// which bypasses pseudo-method macros like .DEFINITE, .WHAT, etc.
        quoted: bool,
        /// True for a call written as sugar, without a `.name` of its own:
        /// a method call on the topic (`.say`, raku's `Term::TopicCall`, whose
        /// `target` is then `$_`), the item contextualizer (`$[1, 2]`, `${...}`)
        /// the `lazy` / `hyper` / `race` statement prefixes, and the
        /// `Array.new(shape => ...)` of a shaped declaration
        /// (`ast::shaped_decl`), the one the compiler reads.
        sugar: bool,
    },
    DynamicMethodCall {
        target: Box<Expr>,
        name_expr: Box<Expr>,
        args: Vec<Expr>,
        modifier: Option<char>,
        /// True for the string-name `\.""` form; false when the name value
        /// itself must be Callable (or a type object), as in `.$name`.
        quoted: bool,
    },
    HyperMethodCall {
        target: Box<Expr>,
        name: Symbol,
        args: Vec<Expr>,
        modifier: Option<char>,
        /// True when the method name was quoted in source.
        quoted: bool,
    },
    HyperMethodCallDynamic {
        target: Box<Expr>,
        name_expr: Box<Expr>,
        args: Vec<Expr>,
        modifier: Option<char>,
    },
    Exists {
        target: Box<Expr>,
        negated: bool,
        delete: DeleteAdverb,
        arg: Option<Box<Expr>>,
        adverb: ExistsAdverb,
    },
    /// Zen slice: `@a[]` — represents all indices of an array.
    ZenSlice(Box<Expr>),
    RoutineMagic,
    /// Phaser used as an rvalue expression: `my $x = INIT { 42 }`
    /// The body is evaluated once at the appropriate phaser time and its result
    /// is stored in a temporary variable for later retrieval.
    PhaserExpr {
        kind: PhaserKind,
        body: Vec<Stmt>,
    },
    Once {
        body: Vec<Stmt>,
    },
    BlockMagic,
    Block(Vec<Stmt>),
    AnonSub {
        body: Vec<Stmt>,
        is_rw: bool,
        /// `is raw` trait. Read together with `is_rw` by the rw-capability
        /// oracle (`is_rw || is_raw || a return-rw in the body`), the same rule
        /// `FunctionDef` states for a named `sub`. Without its own field the
        /// trait was parsed and then dropped, so `my $f = sub () is raw { ... }`
        /// refused an lvalue assignment that rakudo accepts.
        is_raw: bool,
        /// true when this is a bare block `{ }`, false when it's `sub { }`.
        /// Bare blocks are NOT routine boundaries for `return`.
        is_block: bool,
        /// Declarator documentation the parser attached (`my $b = #| doc
        /// {; ... }`); the compiler carries it to the code object.
        #[serde(default)]
        doc: crate::decl_doc::DocSlot,
    },
    AnonSubParams {
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        return_type: Option<String>,
        body: Vec<Stmt>,
        is_rw: bool,
        /// `is raw` trait — see the note on [`Expr::AnonSub::is_raw`].
        is_raw: bool,
        /// Custom routine traits are applied when the anonymous sub is built.
        /// Boxed: see [`AnonSubTraits`].
        custom_traits: AnonSubTraits,
        /// True when this closure was generated by Whatever-currying.
        is_whatever_code: bool,
        /// Which routine declarator the source actually wrote. See
        /// [`RoutineDeclarator`] — it selects the compile path (a `Block` is
        /// not a `return` boundary and types its parameters `Mu`; every
        /// routine spelling is and types them `Any`), the runtime type the
        /// closure reports (`Sub` / `Method` / `Submethod`), and the node the
        /// RakuAST converter emits.
        declarator: RoutineDeclarator,
    },
    CallOn {
        target: Box<Expr>,
        args: Vec<Expr>,
    },
    Lambda {
        param: String,
        body: Vec<Stmt>,
        /// True when this closure was generated by Whatever-currying.
        is_whatever_code: bool,
        /// True when the single parameter is sigilless (`-> \x { }`). A
        /// sigilless binding shadows a same-named term constant (e.g. the
        /// imaginary unit `i`), so the body binder marks it accordingly.
        param_sigilless: bool,
    },
    /// Marks a maximal Whatever-priming scope (ADR-0033). Carries the
    /// un-curried body — `Expr::Whatever`/`Expr::WhateverArg` leaves are still
    /// in place. This is a marker only: it is not a closure and never reaches
    /// the VM as itself. The compiler expands it into the same `Lambda` /
    /// `AnonSubParams { is_whatever_code: true, .. }` that the parser used to
    /// build eagerly (`whatever_curry::build_closure`), so emitted bytecode is
    /// unchanged. `whatever_curry::plant` is the single authority for where
    /// these markers get inserted; in ADR-0033 Phase 1 that authority is still
    /// distributed across the parser's existing `wrap_whatevercode` call sites
    /// (now constructing this marker instead of the closure directly).
    /// The second field is the verbatim source the priming scope was written as, when
    /// the parser knew it: rakudo's `.raku`/`.gist` of a WhateverCode print it (`*.not`).
    WhateverCurry(Box<Expr>, #[serde(default)] Option<String>),
    ArrayLiteral(Vec<Expr>),
    /// A pair expression that was parenthesized, e.g. `(:a(3))`.
    /// At runtime this becomes a ValuePair so it is treated as a positional argument.
    PositionalPair(Box<Expr>),
    /// Array constructed with [...] (reports as "Array" type vs "List" for comma lists).
    /// The bool flag is `true` when a trailing comma was present (e.g. `[x,]`),
    /// which prevents single-element flattening.
    BracketArray(Vec<Expr>, bool),
    /// Capture literal: \(positional..., named...) — mixed exprs separated at compile time.
    /// The bool flag is `true` when it was written with parentheses (`\(x)`) and
    /// `false` for the bare single-term form (`\x`); the two mean the same, but
    /// `.AST` renders them differently.
    CaptureLiteral(Vec<Expr>, bool),
    Index {
        target: Box<Expr>,
        index: Box<Expr>,
        /// true when this index was written with `[...]` (positional subscript);
        /// false when written with `{...}` or `<...>` (associative subscript).
        is_positional: bool,
        /// Which brackets wrote an associative subscript: `%h<a>` is raku's
        /// `Postcircumfix::LiteralHashIndex`, `%h{'a'}` its `HashIndex`.
        spelling: IndexSpelling,
    },
    /// Multi-dimensional indexing with semicolons: @a[$x;$y;$z]
    MultiDimIndex {
        target: Box<Expr>,
        dimensions: Vec<Expr>,
        /// true when the subscript was `[...]` (positional); false when
        /// `{...}` / `<...>` (associative). An associative multi-dim
        /// subscript is a chain of nested Hash keys, not a shape.
        #[serde(default = "default_is_positional")]
        is_positional: bool,
    },
    /// Multi-dimensional index assignment: @a[$x;$y;$z] = value
    MultiDimIndexAssign {
        target: Box<Expr>,
        dimensions: Vec<Expr>,
        value: Box<Expr>,
        /// See `MultiDimIndex::is_positional`.
        #[serde(default = "default_is_positional")]
        is_positional: bool,
    },
    IndexAssign {
        target: Box<Expr>,
        index: Box<Expr>,
        value: Box<Expr>,
        /// true when the assigned subscript was `[...]` (positional);
        /// false when `{...}` / `<...>` (associative). Used to choose
        /// the autovivification kind (Array vs Hash) for missing
        /// intermediate containers in nested writes like
        /// `%h<key>[42] = 17`.
        #[serde(default = "default_is_positional")]
        is_positional: bool,
        /// How the subscript was written (`%h<a>` / `%h{'a'}`); the compiler
        /// does not read it.
        #[serde(default)]
        spelling: IndexSpelling,
    },
    Ternary {
        cond: Box<Expr>,
        then_expr: Box<Expr>,
        else_expr: Box<Expr>,
    },
    AssignExpr {
        name: String,
        expr: Box<Expr>,
        /// True when parsed from `:=` (bind) rather than `=` (assign).
        /// When `true`, the expression should rebind the variable rather
        /// than write through any existing alias.
        is_bind: bool,
    },
    /// A compound assignment with its source-level operator preserved.
    ///
    /// The parser normally expands `x += y` into an ordinary assignment whose
    /// RHS is `x + y`, because that is the shape consumed by the existing
    /// compiler. RakuAST needs the original `+=` distinction, however: raku
    /// exposes it as `MetaInfix::Assign(Infix("+"))`. The expanded expression
    /// remains the execution representation; this marker is transparent to
    /// the compiler and exists so model-layer conversion can recover the
    /// source construct without guessing from the expansion.
    CompoundAssign {
        target: Box<Expr>,
        op: String,
        rhs: Box<Expr>,
        expanded: Box<Expr>,
    },
    Unary {
        op: TokenKind,
        expr: Box<Expr>,
        /// True when `?` / `!` was written as the loose word prefix `so` /
        /// `not`; the compiler does not read it.
        #[serde(default)]
        word: bool,
    },
    PostfixOp {
        op: TokenKind,
        expr: Box<Expr>,
    },
    Binary {
        left: Box<Expr>,
        op: TokenKind,
        right: Box<Expr>,
        /// The source form of a binary the compiler treats as the plain infix
        /// `left OP right`: a colonpair (`:a(1)`) is the same `=>` pair as
        /// `a => 1`, and `^N` is `0 ..^ N`. [`BinaryForm::Infix`] for every
        /// other binary, and for one the parser or compiler synthesizes.
        form: BinaryForm,
    },
    /// A chained comparison `a OP1 b OP2 c ...` (e.g. `1 < 2 < 3`,
    /// `a !before b before c`). `operands.len() == ops.len() + 1`; `ops[i]`
    /// (operator, negated) links `operands[i]` and `operands[i+1]`. This is a
    /// marker only, mirroring `Expr::WhateverCurry`: the compiler's
    /// `Expr::ChainedCompare` arm expands it into the runtime `&&`-conjunction
    /// shape (`crate::chain_compare::expand`) at compile time, evaluating each
    /// operand exactly once, so no operand is duplicated in the durable AST.
    /// Only actual chains (more than one comparison) use this node; a lone
    /// comparison stays a plain `Binary`/`Unary`, matching rakudo's own
    /// `ApplyInfix` rendering.
    ChainedCompare {
        operands: Vec<Expr>,
        ops: Vec<(TokenKind, bool)>,
    },
    /// A hash literal with literal keys. The parser builds it from both the
    /// `{a => 1}` composer and the `%(a => 1)` contextualizer; the compiler
    /// treats the two alike, and [`HashSpelling`] says which one the source
    /// wrote, so the RakuAST boundary renders the node raku has for it.
    Hash(Vec<(String, Option<Expr>)>, HashSpelling),
    Call {
        name: Symbol,
        args: Vec<Expr>,
        /// `true` when the source wrote the call as a listop, without
        /// parentheses (`foo 1, 2`, `foo :a`, a bare `foo`); `false` for
        /// `foo(1, 2)`, `foo()` and for a call the parser or compiler
        /// synthesizes. The compiler ignores it; the RakuAST boundary renders
        /// the node raku has for it (`Call::Name::WithoutParentheses` for a
        /// listop, `Call::Name` otherwise).
        listop: bool,
    },
    /// A write through a method, named routine or callable (ADR-17198).
    /// The form is typed independently of the runtime builtin's name.
    LvalueCall {
        form: crate::lvalue_call::LvalueCallForm,
        args: Vec<Expr>,
    },
    Try {
        body: Vec<Stmt>,
        catch: Option<Vec<Stmt>>,
    },
    Gather(Vec<Stmt>),
    Eager(Box<Expr>),
    /// Item context coercion: `$%hash` or `$@array` — wraps value in Scalar container
    /// so it won't be flattened in list context.
    Itemize(Box<Expr>),
    /// De-itemize the chunk element of a `for … -> @a` binding. Like `.list`
    /// (flattens a one-element itemized-array wrap into its elements), but
    /// preserves the source array's element type so `@a` keeps `array[int]`
    /// instead of collapsing to an untyped `Array`.
    DeitemizeForBind(Box<Expr>),
    Reduction {
        op: String,
        expr: Box<Expr>,
    },
    InfixFunc {
        name: String,
        left: Box<Expr>,
        right: Vec<Expr>,
        modifier: Option<String>,
    },
    HyperOp {
        op: String,
        left: Box<Expr>,
        right: Box<Expr>,
        dwim_left: bool,
        dwim_right: bool,
    },
    /// Hyper operator with a function reference: `>>[&func]<<`, `<<[&func]>>`, etc.
    HyperFuncOp {
        func_name: String,
        left: Box<Expr>,
        right: Box<Expr>,
        dwim_left: bool,
        dwim_right: bool,
    },
    MetaOp {
        meta: String, // "R", "X", "Z"
        op: String,
        left: Box<Expr>,
        right: Box<Expr>,
    },
    /// Feed operator (`==>`, `<==`, `==>>`, `<<==`) — Sequencer precedence (the
    /// loosest infix). Kept as a deferred node (rather than folded into the sink
    /// call immediately) so that an assignment/declaration on the textually-left
    /// side can split it: `my @a = (1,2,3) ==> map {...}` parses with `=` binding
    /// tighter than `==>`, becoming `(my @a = (1,2,3)) ==> map {...}`. `source`
    /// flows into `sink`; `append` distinguishes `==>>`/`<<==` from `==>`/`<==`.
    /// `left_is_source` records whether the textually-left operand is the source
    /// (`==>`) or the sink (`<==`), so the split knows which side to wrap.
    Feed {
        source: Box<Expr>,
        sink: Box<Expr>,
        append: bool,
        left_is_source: bool,
    },
    /// Run `body` and yield its last value.
    ///
    /// This node is overloaded: it is *both* the AST for a genuine source
    /// `do { ... }` block *and* the generic "run these statements, yield a
    /// value" vehicle that around forty parser/compiler desugars build (the
    /// chained-comparison temp-var lowering, `cas`, compound assignment,
    /// `.=` writeback, item context `$( ... )`, ...). Only the first kind is a
    /// Raku block, and `origin` is what tells them apart — see
    /// [`DoBlockOrigin`]. Build a desugar's node with
    /// [`Expr::desugar_block`] rather than writing the origin out by hand.
    DoBlock {
        body: Vec<Stmt>,
        /// The block's own label, or the `__mutsu_check_phaser__` sentinel a
        /// lifted CHECK phaser body carries. Whether the node is a source-level
        /// block is `origin`'s job, not this field's.
        label: Option<String>,
        origin: DoBlockOrigin,
    },
    DoStmt(Box<Stmt>),
    /// `last` / `next` / `redo`, optionally labelled. `value` is v6.e's
    /// `last VALUE` / `next VALUE`: the loop ends (or the iteration does) and
    /// `VALUE` is the iteration's contribution to the loop's result list. A
    /// `Label` value is the labelled form spelled as an argument
    /// (`last(FOO)`), decided at run time. Never set for `redo`.
    ///
    /// `take_value` marks a valued form whose loop is lowered to a `gather`
    /// (`do while`, `do loop`, `lazy for`): such a loop collects its values by
    /// `take`, so the value is taken before the signal is raised.
    ControlFlow {
        kind: ControlFlowKind,
        label: Option<String>,
        value: Option<Box<Expr>>,
        take_value: bool,
    },
    IndirectTypeLookup(Box<Expr>),
    /// `::(EXPR)::Name` / `::(EXPR)::A::B` / `::(EXPR)::`: an indirect lookup
    /// followed by static name segments. `tail` is the `::`-joined static
    /// suffix (`"::A::B"`, empty for none) and `trailing` records a final bare
    /// `::`. It looks up the same symbol as `IndirectTypeLookup(EXPR ~ tail)`
    /// — Rakudo resolves `::($n)::` to the package itself, not its stash — and
    /// keeps the segments apart only so RakuAST can render the name's parts.
    IndirectTypeLookupTail {
        head: Box<Expr>,
        tail: Box<str>,
        trailing: bool,
    },
    IndirectCodeLookup {
        package: Box<Expr>,
        name: String,
        /// Whether the source selected its package through `CALLER::(...)`.
        caller: bool,
    },
    /// Symbolic variable dereference: $::("name"), @::("name"), %::("name")
    /// Resolves a variable by name at runtime. The sigil is "$", "@", or "%".
    SymbolicDeref {
        sigil: String,
        expr: Box<Expr>,
    },
    /// Symbolic variable dereference assignment: $::("name") = value
    SymbolicDerefAssign {
        sigil: String,
        expr: Box<Expr>,
        value: Box<Expr>,
    },
    /// Indirect type lookup assignment: ::('$name') = value
    IndirectTypeLookupAssign {
        expr: Box<Expr>,
        value: Box<Expr>,
    },
    /// Binding through a name computed at run time: `$::($p)::A::x := v`
    /// (`sigil` "$"/"@"/"%"/"&") or `::($p)::A := v` (`sigil` empty; the last
    /// segment may carry its own sigil, `::($p)::('$x') := v`). `expr` is the
    /// whole name; the target is the last segment, bound in the stash of the
    /// package the leading segments name.
    IndirectSymbolBind {
        sigil: String,
        expr: Box<Expr>,
        value: Box<Expr>,
    },
    PseudoStash(String),
    /// Hash hyperslice: %hash{**}:adverb
    HyperSlice {
        target: Box<Expr>,
        adverb: HyperSliceAdverb,
    },
}

/// What a [`Expr::DoBlock`] node actually is.
///
/// The node has two unrelated jobs, and telling them apart matters wherever a
/// question is really being asked about *Raku block scope* rather than about
/// "some statements that yield a value". The motivating one is `let`/`temp`:
/// those save the previous value and resolve it — restore on failure, commit
/// on success — **at the end of the enclosing block**. A synthesized wrapper
/// is not that block, so resolving a save at one would resolve it far too
/// early (GH-7635).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum DoBlockOrigin {
    /// Real `{ ... }` braces the user wrote, which *are* a Raku block: `do {
    /// ... }`, a labelled `L: { ... }`, and the statement prefixes whose block
    /// runs inline in the current frame (`lazy`/`sink`/`quietly`).
    SourceBlock,
    /// A parser or compiler desugar using the node as a generic sequencing
    /// vehicle. It introduces no scope of its own, so a `let` inside one still
    /// belongs to whatever real block encloses it.
    ///
    /// Item context `$( ... )` is deliberately here: `{ $seen = $(let $a = 23;
    /// $a); Mu }` restores `$a` when the *outer* block fails, an idiom roast
    /// leans on throughout (`S04-blocks-and-statements/let.t`). String
    /// interpolation `"{ ... }"` is here too — measured against Rakudo, its
    /// block does not resolve a save either.
    Desugar,
}

/// The `:delete` adverb beside an `:exists`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum DeleteAdverb {
    /// Not written.
    Absent,
    /// `:!delete`: nothing is deleted, but a `:p` or `:kv` for one key answers
    /// as it does with a `:delete`.
    Off,
    /// `:delete`.
    On,
}

/// Secondary adverb on :exists subscript adverb
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ExistsAdverb {
    None,
    Kv,
    NotKv,
    P,
    NotP,
    NotV,
    /// Invalid combos that should die at runtime
    InvalidK,
    InvalidNotK,
    InvalidV,
}

#[derive(Debug, Clone, Copy, Hash, serde::Serialize, serde::Deserialize)]
pub enum HyperSliceAdverb {
    Kv,
    K,
    V,
    Tree,
    DeepK,
    DeepKv,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum ControlFlowKind {
    Last,
    Next,
    Redo,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum CallArg {
    Positional(Expr),
    Named {
        name: String,
        value: Option<Expr>,
        /// How the pair was written (`:a(1)`, `:a`, `:!a`, `:$a`, `a => 1`);
        /// the compiler does not read it.
        #[serde(default)]
        form: BinaryForm,
    },
    /// Capture slip: `|c` — flatten a capture variable into the argument list
    Slip(Expr),
    /// Invocant colon: `foo($obj:)` — call sub `foo` as a method on `$obj`
    Invocant(Expr),
}

/// Execution mode for `for` loops.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ForMode {
    Normal,
    Race,
    Hyper,
    /// `lazy for` — loop body executes lazily (not until Seq is consumed)
    Lazy,
}

/// The declaration a [`Stmt::PackageRuntimeBody`] belongs to.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum PackageRuntimeDecl {
    /// A `class`/`grammar` declaration, with its lexical flag and site id.
    Class { is_lexical: bool, decl_id: u64 },
    /// A brace-scoped `package`/`module`.
    Package,
}

/// The package declarator of an `augment`. Only a class can be augmented (a
/// grammar is one, and so is an enum); the word names what is not one in the
/// error.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum AugmentKind {
    Class,
    Grammar,
    Role,
    Module,
    Package,
}

impl AugmentKind {
    pub const ALL: [AugmentKind; 5] = [
        AugmentKind::Class,
        AugmentKind::Grammar,
        AugmentKind::Role,
        AugmentKind::Module,
        AugmentKind::Package,
    ];

    /// The declarator as the source spells it.
    // Cost: O(1).
    pub fn word(self) -> &'static str {
        match self {
            AugmentKind::Class => "class",
            AugmentKind::Grammar => "grammar",
            AugmentKind::Role => "role",
            AugmentKind::Module => "module",
            AugmentKind::Package => "package",
        }
    }
}

/// The declarator keyword used for a `Stmt::Package`. Determines the
/// `package-kind` reported by X::Attribute::Package.
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum PackageKind {
    Module,
    Package,
    Grammar,
}

/// The source spelling of an enum's variant body, retained for RakuAST.
///
/// Runtime enum registration only needs the normalized `(name, value)` pairs,
/// but Rakudo's AST preserves whether the source used a word quote or a
/// parenthesized pair list.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum EnumVariantForm {
    Words,
    /// A `< >` body whose text is not its words joined by single spaces
    /// (`< >`, `< Red Green >`): the text between the brackets as written.
    WrittenWords(Box<str>),
    QuoteWords,
    /// A `<< >>` / `« »` body with its text as written (spacing, colonpair atoms).
    WrittenQuoteWords(Box<str>),
    PairList,
    /// A parenthesized body of one element written without a comma
    /// (`(a => 3)`, `(:a(1))`, `('a')`): RakuAST holds the element itself,
    /// not a one-operand list, written in this form.
    Lone(BinaryForm),
    /// A parenthesized pair list with a colonpair spelling the variants do
    /// not keep (`:x(1)`, `:y`): how each element was written.
    WrittenPairs(Vec<BinaryForm>),
    Computed,
}

fn default_enum_variant_form() -> EnumVariantForm {
    EnumVariantForm::Words
}

impl PackageKind {
    pub fn as_str(self) -> &'static str {
        match self {
            PackageKind::Module => "module",
            PackageKind::Package => "package",
            PackageKind::Grammar => "grammar",
        }
    }
}

/// Why a name is in the interpreter's readonly set. Rakudo reports several
/// distinct exceptions for "you cannot assign to this", and which one it
/// picks is a property of the *lvalue*, not of the assignment site:
///
/// * a readonly **binding** that still owns a `Scalar` container (a non-`is rw`
///   sub/block parameter, a `for`-loop named alias) — `X::AdHoc`,
///   "Cannot assign to a readonly variable or a value";
/// * a **sigiled variable** that has no container at all because it was bound
///   straight to an immutable value (`my $x := 42`, `my constant $PI = 3.14`,
///   a topic aliased to a literal) — `X::AdHoc`,
///   "Cannot assign to an immutable value";
/// * a name that denotes the immutable **value** itself rather than a variable
///   (a sigilless `constant PI` / `\c` term, an `is List` array) — the
///   assignment reaches `infix:<=>` on the value, giving the specific
///   `X::Assignment::RO`, "Cannot modify an immutable TYPE (VALUE)";
/// * a **sigiled variable** bound straight to a TYPE OBJECT (`$s := IB`) —
///   `X::AdHoc`, "assign requires a concrete object (got a IB type object
///   instead)" ([`ReadonlyKind::TypeObject`]).
///
/// Recording the kind where the readonly-ness is *decided* keeps these apart
/// without any name-based guessing at the (single, shared) check site.
///
/// [`ReadonlyKind::ImmutableDeep`] is a fourth, narrower kind layered on top
/// of the `Immutable` case: not a fresh exception class, but an extra fact
/// the same binding carries (see its own doc comment).
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    Hash,
    serde::Serialize,
    serde::Deserialize,
    bincode::Encode,
    bincode::Decode,
)]
pub enum ReadonlyKind {
    /// Readonly binding with a container behind it: parameters, `for` aliases.
    Alias,
    /// Sigiled variable bound directly to an immutable value (no container).
    Immutable,
    /// The name *is* an immutable value (sigilless term, immutable container).
    ImmutableValue,
    /// Like [`Self::Immutable`] (same "Cannot assign to an immutable value"
    /// on `$_ = ...`), plus a second refusal `Immutable` does not carry:
    /// method-based mutation through the binding is blocked too (`.value =
    /// ...` on a `Pair`/`Mix`/`Set`/`Bag` item). Used for the implicit `for`
    /// topic over an immutable `QuantHash` (ADR-0097 §5 slice 4's
    /// `deep_readonly`, formerly a `__mutsu_deep_readonly::<name>` env
    /// marker written and probed independently of the readonly-set mark it
    /// always accompanied): `for $b.values { $_ = 1 }` and `for $b.values {
    /// .value = 1 }` are refused for the same underlying reason, so they now
    /// share one mark instead of two side-by-side ones that could drift out
    /// of sync (see `Interpreter::restore_topic_readonly`, which used to
    /// restore only the `Alias`/`Immutable`/`ImmutableValue` half and always
    /// clear the deep half regardless of what the enclosing scope needed).
    ImmutableDeep,
    /// Sigiled variable bound directly to a TYPE OBJECT (`$s := IB`, `$s :=
    /// Int`), no container at all — like [`Self::Immutable`], but rakudo's
    /// wording for this shape names the type instead of the generic
    /// "immutable value": `X::AdHoc`, "assign requires a concrete object
    /// (got a IB type object instead)" (#9730).
    TypeObject,
}

/// What role a [`Stmt::Given`] plays in a `with`-family desugar.
///
/// The desugar is lossy on its own: `STMT with X` becomes
/// `given X { if $_.defined { STMT } }`, which a hand-written
/// `(STMT if $_.defined) given X` also produces. `Stmt::Given`'s `with_kind`
/// carries the distinction so the RakuAST converter can render
/// `StatementModifier::With` / `::Without` instead of guessing.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum GivenWithKind {
    /// `STMT with EXPR` -- run `STMT` when the topic is defined.
    With,
    /// `STMT without EXPR` -- run `STMT` when the topic is NOT defined.
    Without,
    /// Not a keyword: the topicalizing `given` the `with`-family BLOCK forms
    /// wrap a `{ ... }` body in, so `$_` is established by the `given` opcode.
    /// raku does not model it as a `given` at all -- it is the
    /// `implicit-topic` `Block` of `Statement::With` / `::Without` /
    /// `::Orwith`.
    BlockTopic,
    /// The same scaffold, for a body written with an explicit signature
    /// (`with X -> $a { }`), which additionally binds the parameter inside the
    /// `given`. raku spells that as a `PointyBlock`, a shape the converter does
    /// not build yet -- so it is tagged distinctly, to report the boundary
    /// rather than render an implicit-topic block that has swallowed the
    /// binding.
    BlockTopicPointy,
}

/// Which `with`-family BLOCK keyword the parser desugared into a [`Stmt::If`].
///
/// Like [`GivenWithKind`] this exists because the desugar cannot be read back
/// off the resulting shape -- see `Stmt::If`'s `with_kind`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum WithBlockKind {
    /// `with EXPR { ... }` -- run the block, topicalized, when `EXPR` is defined.
    With,
    /// `without EXPR { ... }` -- run the block when `EXPR` is NOT defined.
    Without,
    /// `orwith EXPR { ... }` -- a `with` continuation clause, nested in the
    /// preceding conditional's else branch.
    Orwith,
    /// `elsif EXPR { ... }` -- nested in the preceding conditional's else
    /// branch, as `else { if EXPR { ... } }` is, but with a condition that
    /// belongs to the block the whole conditional is in.
    Elsif,
}

impl WithBlockKind {
    /// Whether this clause continues the conditional before it.
    // Cost: O(1).
    pub fn continues_chain(self) -> bool {
        matches!(self, WithBlockKind::Orwith | WithBlockKind::Elsif)
    }
}

/// Whether `else_branch` is the next clause of an `if` chain (an `elsif` or
/// an `orwith`) and not a written `else` block.
// Cost: O(1).
pub fn is_chain_clause(else_branch: &[Stmt]) -> bool {
    matches!(else_branch, [Stmt::If { with_kind: Some(kind), .. }] if kind.continues_chain())
}

/// The payload of [`Stmt::UndeclaredRoutine`].
#[derive(
    Debug, Clone, Hash, serde::Serialize, serde::Deserialize, bincode::Encode, bincode::Decode,
)]
pub struct UndeclaredRoutineCall {
    /// The routine name the unit calls.
    pub name: String,
    /// The line of the first call.
    pub line: i64,
    /// The "Did you mean" candidates, computed when the check ran.
    pub suggestions: Vec<String>,
}

/// One entry of [`Stmt::NestedTypeShells`].
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct NestedTypeShell {
    /// The packages enclosing the declaration inside its top-level statement,
    /// outermost first, as written (a `GLOBAL::` prefix makes one absolute).
    /// Empty = the package the top-level statement itself is in.
    pub packages: Vec<String>,
    /// The `my` variables of those packages' bodies that code of the
    /// declaration may name, each with the number of `packages` that spell its
    /// body's own one: one more than there are for the declaration's own body,
    /// when `decl` holds its routines alone.
    pub homes: Vec<(String, u32)>,
    /// The package variables of the declaration and of those packages that
    /// such code means, whatever the declaration's surroundings have under the
    /// name.
    pub ours: Vec<String>,
    /// The types that the body around the routines of `decl` declares, when
    /// `decl` holds its routines alone: they mean those by the bare name.
    pub body_types: Vec<Stmt>,
    /// The class or role declaration, as written, or a `Stmt::Package` holding
    /// the `our` routines of such a class.
    pub decl: Stmt,
}

/// The declaration a lifted variable trait runs for.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct VarTraitSite {
    /// The key `Variable.block.add_phaser` files its phasers under.
    pub site: String,
    /// The type of the code object that owns the declaration (`Sub`,
    /// `Method`, `Submethod`, `Block`), as `Variable.block.^name` reports it.
    pub owner: String,
}

/// One step of a lifted variable-trait application (ADR-12131, #14463): what
/// the BEGIN prologue and the declaring scope's phaser queues do around a
/// `my $x is foo` declaration, as a typed node instead of a synthetic trait
/// name.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum VarTraitOp {
    /// Applies the user trait `trait_name` (with its argument) to the variable.
    /// `is_our` marks an `our` declaration, which the handler reads as
    /// `$*SCOPE`.
    Apply {
        trait_name: String,
        arg: Option<Expr>,
        is_our: bool,
    },
    /// Sets, or with `None` clears, the declaration site the traits applied
    /// after it file their `Variable.block` phasers under.
    Site(Option<VarTraitSite>),
    /// Replays the phasers of `kind` (`ENTER`, `LEAVE`, ...) filed under
    /// `site`.
    Replay { site: String, kind: String },
    /// Pushes the variable's current value, which the declaration that
    /// follows would overwrite (the declaration of a lifted variable whose
    /// block's `ENTER` queue may have seeded it).
    SeedStash,
    /// Pops the value [`VarTraitOp::SeedStash`] pushed and puts it back when it
    /// is defined.
    SeedRestore,
    /// Gives the variable, just declared from its static cell `from`, that
    /// cell's custom descriptor, if it has one: the variable's container is
    /// then a cell of its own carrying it (ADR-20492 §5.4). Rakudo's
    /// per-entry Scalar is a clone of the static one, descriptor included.
    CloneDescriptor { from: String },
    /// Marks the assignment that follows as the declaration's initializer,
    /// split off a declaration whose user traits were lifted: a role a trait
    /// mixed into the `@`/`%` gets `STORE(..., :INITIALIZE)` (#21609).
    Initializer,
}

/// What a [`Stmt::Take`] hands over, and to whom.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum TakeKind {
    /// `take`: a value for the innermost `gather`.
    Take,
    /// `take-rw`: as `take`, but an lvalue gives its container (a shared
    /// `ContainerRef` cell), so the gathered item stays `=:=` to the original.
    Rw,
    /// The value of one iteration of a loop used as an expression (`do while`,
    /// `do loop`, `lazy for`). The compiler makes it, the parser never does;
    /// it goes to the loop's own sequence, and a `take` in the body passes
    /// that sequence by.
    LoopValue,
}

impl TakeKind {
    /// The routine that takes this way.
    // Cost: O(1).
    pub(crate) fn name(self) -> &'static str {
        if self == Self::Rw { "take-rw" } else { "take" }
    }

    /// The kind of a call spelled `take` or `take-rw`.
    // Cost: O(1).
    pub(crate) fn of_name(name: &str) -> Self {
        if name == "take-rw" {
            Self::Rw
        } else {
            Self::Take
        }
    }
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum Stmt {
    VarDecl {
        name: String,
        /// True only when the parser/lowerer created an unnamed declaration.
        /// Source identifiers may legally resemble anonymous temporary names.
        anonymous: bool,
        expr: Expr,
        type_constraint: Option<String>,
        is_state: bool,
        is_our: bool,
        is_dynamic: bool,
        is_export: bool,
        export_tags: Vec<String>,
        /// Custom variable `is` traits as `(trait_name, optional_arg_expr)`.
        custom_traits: Vec<(String, Option<Expr>)>,
        /// True when the declaration carries an explicit initializer
        /// (`my T $x = ...`, a `for`/`loop` binding's seed, ...). It is a
        /// field of the declaration, not a `custom_traits` entry, so that list
        /// holds only the traits the program wrote.
        has_initializer: bool,
        /// `Some` for a `constant` declaration, with the sigil it was written
        /// with (a field of the declaration, not a `custom_traits` entry).
        constant: Option<ConstantSigil>,
        /// `Some` for a binding declaration (`my $x := …`, `my &f := …`).
        bind: Option<bind_decl::BindKind>,
        /// How the parser desugared the declaration and what it wrote that the
        /// canonical tree drops (`my @a[3]`, `%h{Str}`, `is dynamic(ARG)`).
        marks: var_marks::VarMarks,
        /// Optional `where` constraint expression for inline subset typing
        where_constraint: Option<Box<Expr>>,
    },
    /// Mark a variable as readonly (used for `:=` binding desugaring).
    /// The [`ReadonlyKind`] records *why* it is readonly, which decides the
    /// exception Rakudo reports for an assignment through it.
    MarkReadonly(String, ReadonlyKind),
    /// The site of a `method` declared in a nested block of a package body
    /// (`class C { do { sub helper { }; method m { helper() } } }`).
    ///
    /// A `method` declarator is has-scoped: it installs the method in the
    /// package wherever it lexically sits, while its body closes over the
    /// block's lexicals. The parser therefore hoists the declaration itself to
    /// the package body (carrying `nested_capture_index`, the
    /// same `index`) and leaves this marker in the block. When the block runs,
    /// `closure` -- an anonymous method with the declaration's signature and
    /// body -- is built only for the lexical capture the ordinary closure
    /// machinery computes; the class-body walk then gives that capture to the
    /// hoisted method with the same `index`. `routines` names the `sub`s and
    /// `proto`s the enclosing blocks declare: they live in the routine
    /// registry, not in the closure env, and the registry forgets them when
    /// the block exits, so they are resolved into the capture as `&name`
    /// while it is live. A sigil-less constant of the blocks stands among them
    /// under its term key: `closure` holds its value, not its name. See
    /// `rakuast::nested_methods`.
    NestedMethodCapture {
        index: u32,
        /// The `index` of the first method hoisted from the same statement
        /// list: the methods of one block share the block's lexicals, so a
        /// write one of them makes is visible to its siblings.
        group: u32,
        closure: Box<Expr>,
        routines: Vec<Symbol>,
    },
    /// The compile-time installation and composition of the `our` classes
    /// and roles declared inside the code of one top-level statement
    /// (#10470, #10494): a routine, block or loop body. Rakudo composes such
    /// a type when it compiles the declaration, so the composed roles' bodies
    /// run then, whether or not the enclosing code ever runs. The BEGIN
    /// prologue (ADR-0134) puts this marker where that statement's
    /// BEGIN-time effects go, so the shells register after the unit's earlier
    /// declarations and see its lexicals in their static state; the compiler
    /// emits a declaration-only shell registration for each entry
    /// (`Compiler::emit_type_decl_shell`). The declarations themselves stay in
    /// place, and an analysis walking the tree sees them there, not here.
    NestedTypeShells(Vec<NestedTypeShell>),
    /// Raise the CHECK-time "Undeclared routine" error for a call. Emitted by
    /// the undeclared-routine check after the BEGIN prologue, guarded by the
    /// `:if` conditions of the conditional `use`s whose exports were the
    /// call's only explanation: when every one of them was False, nothing
    /// declared the routine (ADR-0134 §2.1.6, #10331).
    UndeclaredRoutine(Box<UndeclaredRoutineCall>),
    /// Marks the end of the main unit's BEGIN prologue and its
    /// undeclared-routine guards (ADR-0134). An error raised before this
    /// point is a compile-time failure, which skips the END phasers (#10977).
    BeginPrologueEnd,
    /// Runs the closures `$*CU.add-check-code` queued on the main unit, after
    /// its CHECK phasers and before INIT.
    RunCheckCode,
    /// Where the unit's mainline starts: after its CHECK, INIT, PRE and ENTER
    /// phasers. Rakudo installs the unit's END phasers here, so a unit that is
    /// left before this point runs none of them (#23640), except by an `exit`
    /// in a CHECK. Only units with an END phaser have it.
    MainlineStart,
    Assign {
        name: String,
        expr: Expr,
        op: AssignOp,
        /// True when the source assignment target was a sigilless term
        /// (`name = value`), rather than a sigiled scalar (`$name = value`).
        /// The two spellings share an environment key but are distinct lexical
        /// namespaces, so the compiler must retain this bit when a sigilless
        /// parameter shadows an enclosing scalar of the same name.
        #[serde(default)]
        target_is_sigilless: bool,
    },
    SubDecl {
        name: Symbol,
        name_expr: Option<Expr>,
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        return_type: Option<String>,
        associativity: Option<String>,
        precedence_trait: Option<(String, String)>,
        signature_alternates: Vec<(Vec<String>, Vec<ParamDef>)>,
        body: Vec<Stmt>,
        multi: bool,
        is_rw: bool,
        is_raw: bool,
        is_export: bool,
        export_tags: Vec<String>,
        is_test_assertion: bool,
        supersede: bool,
        /// `our` / `anon` as written; the default `my` otherwise.
        #[serde(default)]
        scope: SubScope,
        /// Custom `is` traits (non-builtin trait names like `me'd`) with optional argument expression
        custom_traits: Vec<(String, Option<Expr>)>,
        /// `is hidden-from-backtrace`, a field of the declaration so that it is
        /// not a `custom_traits` entry a user `trait_mod:<is>` could see.
        is_hidden_from_backtrace: bool,
        /// Where the name, signature and block were written (ADR-10723
        /// Stage 2); `None` for a declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::RoutineSpans>>,
    },
    TokenDecl {
        name: Symbol,
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        body: Vec<Stmt>,
        /// Source-level regex tree, when this declaration was parsed from a
        /// static body. The body remains normalized for execution.
        #[serde(default)]
        source_regex: Option<crate::regex_tree::RegexTree>,
        /// `regex` shares the legacy TokenDecl execution path but has a
        /// distinct RakuAST declaration node.
        #[serde(default)]
        regex_kind: crate::regex_tree::RegexDeclKind,
        multi: bool,
        /// `my token foo` — lexically scoped; a duplicate is X::Redeclaration.
        is_my: bool,
        /// `our token foo` — package scoped; a duplicate is X::Redeclaration.
        is_our: bool,
        /// `token foo is export` — the Regex is importable under `&foo`.
        is_export: bool,
        /// Tags named by `is export(:TAG)`; `["DEFAULT"]` for a bare `is export`.
        export_tags: Vec<String>,
        /// The `is` traits a user `trait_mod:<is>` may take, with their
        /// arguments, as on a `SubDecl`.
        #[serde(default)]
        custom_traits: Vec<(String, Option<Expr>)>,
    },
    RuleDecl {
        name: Symbol,
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        body: Vec<Stmt>,
        /// Source-level regex tree, when this declaration was parsed from a
        /// static body. The body remains normalized for execution.
        #[serde(default)]
        source_regex: Option<crate::regex_tree::RegexTree>,
        multi: bool,
        /// `rule foo is export` — the Regex is importable under `&foo`.
        is_export: bool,
        /// Tags named by `is export(:TAG)`; `["DEFAULT"]` for a bare `is export`.
        export_tags: Vec<String>,
        /// The `is` traits a user `trait_mod:<is>` may take, with their
        /// arguments, as on a `SubDecl`.
        #[serde(default)]
        custom_traits: Vec<(String, Option<Expr>)>,
        /// The scope as written (`my rule foo`, `our rule foo`): the RakuAST
        /// boundary shows it, as for a `TokenDecl`.
        #[serde(default)]
        is_my: bool,
        #[serde(default)]
        is_our: bool,
    },
    ProtoToken {
        name: Symbol,
        /// The proto's own signature (`proto token p($*K) {*}`): its `$*`
        /// parameters are bound around every candidate's match.
        #[serde(default)]
        param_defs: Vec<ParamDef>,
        /// The declarator (`proto regex`) and the scope (`my proto token`) as
        /// written: the RakuAST boundary shows them, execution ignores them.
        #[serde(default)]
        regex_kind: crate::regex_tree::RegexDeclKind,
        #[serde(default)]
        is_my: bool,
        #[serde(default)]
        is_our: bool,
    },
    Package {
        name: Symbol,
        body: Vec<Stmt>,
        /// The declarator keyword used (`module`, `package`, `grammar`), which
        /// determines `package-kind` in the X::Attribute::Package error raised
        /// when a `has` attribute is declared in this package's body.
        kind: PackageKind,
        custom_traits: Vec<(String, Option<Expr>)>,
        /// True for `unit module Foo;` / `unit package Foo;` where the scope
        /// extends to the rest of the enclosing scope, false for brace-scoped
        /// `package Foo { ... }`.
        is_unit: bool,
        /// True when declared with `my package` (lexically scoped).
        is_my: bool,
        /// The declaration's identity (`next_class_decl_id`): a `my package`
        /// is stored under `Name\0<decl_id>`, so two declarations of one name
        /// keep separate stashes (#17477). 0 for one the parser did not write.
        #[serde(default)]
        decl_id: u64,
        /// Where the name and block were written (ADR-10723 Stage 2); `None`
        /// for a declaration nobody wrote or a `unit` one.
        #[serde(default)]
        spans: Option<Box<parsed::PackageSpans>>,
    },
    /// The run-time part of a class or package body whose declaration the
    /// BEGIN prologue moved ahead (ADR-0134 §7, slice 1 residue). It re-enters
    /// the declared package at the declaration's source position and runs the
    /// body's bare statements and variable initializers there. The prologue
    /// keeps the declaration with only its BEGIN-time part.
    PackageRuntimeBody {
        name: Symbol,
        /// The run-time statements, in source order.
        body: Vec<Stmt>,
        /// The `my` lexicals the declaration's body declares, which `body`
        /// reads and writes through the package's static store.
        lexicals: Vec<String>,
        /// The body's own package aliases, which shadow caller local slots
        /// without becoming entries in the private lexical store.
        our_names: Vec<String>,
        /// The `our`-scoped sigilless `constant`s the declaration's body
        /// declares, as spelled: a bare word here means the package's.
        constants: Vec<String>,
        /// The plain `sub`s and `proto`s the declaration's body declares, which
        /// hide the imported routines of their names in `body`.
        #[serde(default)]
        routines: Vec<Symbol>,
        /// Which declaration the body belongs to, so the package name is
        /// qualified the way that declaration's own registration qualifies it.
        decl: PackageRuntimeDecl,
    },
    Return(Expr),
    For {
        iterable: Expr,
        param: Option<String>,
        param_def: Box<Option<ParamDef>>,
        params: Vec<String>,
        /// Full ParamDef list for multi-param pointy blocks (`-> $a, $b = 7`),
        /// aligned 1:1 with `params`. Empty for single-param / non-pointy loops.
        /// Carries per-param optionality and default expressions so the compiler
        /// can emit an arity check and default-value binds.
        params_def: Vec<ParamDef>,
        body: Vec<Stmt>,
        label: Option<String>,
        mode: ForMode,
        /// True when `<->` is used, making all params rw.
        rw_block: bool,
        /// True when `-> {}` (empty pointy block) was used, meaning the block
        /// explicitly declares zero parameters. Passing any argument should throw.
        explicit_zero_params: bool,
        /// True when this loop came from the `EXPR for LIST` **statement
        /// modifier** form rather than the `for LIST { ... }` block form. A
        /// modifier body is not a block: it is evaluated in the enclosing
        /// scope, so a placeholder in it (`{ say $^b for 1, 2 }`) belongs to
        /// the *enclosing* block, not to the loop. The block form is its own
        /// placeholder scope (`for @a { $^x }` gives the loop the parameter).
        #[serde(default)]
        is_statement_modifier: bool,
        /// The block references `&?BLOCK` and therefore needs a callable value
        /// while its ordinary, inline `ForLoop` execution is in progress.
        #[serde(default)]
        uses_block_magic: bool,
    },
    Say(Vec<Expr>),
    Put(Vec<Expr>),
    Print(Vec<Expr>),
    Note(Vec<Expr>),
    Call {
        name: Symbol,
        args: Vec<CallArg>,
        /// Written as a listop, without parentheses; see [`Expr::Call`].
        listop: bool,
    },
    /// `use v6`, `use v6.e.PREVIEW`: the unit's language version, as written
    /// after the `v` (`6`, `6.e.PREVIEW`). The parser has already put the
    /// normalized revision in effect; the statement does nothing at run time
    /// (#21127: it is not a `Use` of a pseudo-module).
    LanguageVersion {
        version: String,
    },
    Use {
        module: String,
        arg: Option<Expr>,
        /// Import tags specified as colonpairs (e.g. `:ALL`, `:others`).
        /// Empty means default import (:DEFAULT).
        tags: Vec<String>,
        /// Condition from the `if` pragma's `:if(EXPR)` adverb
        /// (`use Foo:if($cond)`): the module is loaded only when `EXPR` is true.
        /// At a unit's top level it is evaluated in the BEGIN prologue
        /// (ADR-0134 §2.1.6). `None` for an unconditional `use`.
        condition: Option<Box<Expr>>,
        /// The names the parse-time export scan imported for a conditional
        /// `use` (empty for an unconditional one). When the condition turns
        /// out False they were never imported, so the undeclared-routine check
        /// must not count them as declared (ADR-0134 §2.1.6, #10331).
        if_imports: Vec<String>,
        /// The routine names the parse-time export scan imported into the
        /// `use`'s scope (the same set for a conditional one). A CHECK-time
        /// resolver that pushed the enclosing scope (`resolve-lexical`, Red's
        /// `red-compile`) finds them there, as rakudo's finds the import in
        /// the block's pad; the scan's scopes are gone after the parse.
        imports: Vec<String>,
        /// The statement's parse site (ADR-17558): the key under which the
        /// map its module's `sub EXPORT` returned when the parse loaded the
        /// module is kept, so every run of the statement installs that map
        /// rather than running the hook again (`0`: the parse took no site).
        site: u32,
    },
    /// `no Module ...;` — disable pragma/module effects for current lexical scope.
    No {
        module: String,
        /// Positional argument (e.g. `no Module BareWord`), if any. Mirrors
        /// `Use { arg }`; used for undeclared-symbol detection.
        arg: Option<Expr>,
    },
    /// `need Module;` — load module without importing exports
    Need {
        module: String,
    },
    /// `import Module :tag;` — import exports from an already-declared/loaded module.
    /// `arg` holds the positional arguments (`import M <&f>`): an `import`
    /// runs no `sub EXPORT`, so with no tag beside them nothing is imported.
    Import {
        module: String,
        tags: Vec<String>,
        arg: Option<Expr>,
    },
    Block(Vec<Stmt>),
    /// A step of a lifted variable-trait application on the declared variable
    /// `name`; see [`VarTraitOp`].
    VarTrait {
        name: String,
        op: VarTraitOp,
    },
    /// Non-lexical statement sequence used by parser desugarings.
    SyntheticBlock(Vec<Stmt>),
    /// `my $x will begin { ... }` lowered: the declaration followed by one
    /// phaser per `will` trait, run in order in the enclosing scope like a
    /// [`Stmt::SyntheticBlock`]. Built only by [`var_will::group`], which
    /// fixes the layout its readers rely on (ADR-21128).
    WillGroup(Vec<Stmt>),
    /// A declaration that binds, lowered with its bookkeeping: a `VarDecl`
    /// marked [`var_marks::VarMarks::bound`] (`my @a := ...`, a pointy or
    /// destructured parameter that aliases its source), with the statements
    /// around it (a trailing re-read, an alias mark), run in order in the
    /// enclosing scope like a [`Stmt::SyntheticBlock`]. Built only by
    /// [`var_marks::bind_group`] (ADR-21128).
    BindGroup(Vec<Stmt>),
    /// A scalar bound to a literal, `my $x := 5`: the readonly mark, then the
    /// declaration (`[MarkReadonly, VarDecl { bind: Scalar }]`), run in order in
    /// the enclosing scope. Built only by [`bind_decl::expand`] (ADR-21128).
    ReadonlyBindGroup(Vec<Stmt>),
    /// A destructuring declaration, `my ($a, $b) = RHS` / `my ($a, $b) := RHS`,
    /// lowered: the predeclared targets, the staging temporary holding the
    /// right-hand side (a [`Stmt::BindGroup`] in binding mode), one step per
    /// target, and the result list last. Run in order in the enclosing scope.
    /// Built only by [`signature_decl::destructure_group`] (ADR-21128).
    DestructureGroup(Vec<Stmt>),
    /// A bare group declaration, `my ($a, @b);`, lowered: one plain
    /// `VarDecl` per element, in order, declared in the enclosing scope. As an
    /// expression it is the list of the declared variables. Built only by
    /// [`signature_decl::group_declaration`] (ADR-21128).
    GroupDecl(Vec<Stmt>),
    /// A sigilless term declaration that binds no container, `my \x = 5` /
    /// `my \x .= new`, lowered: the term's `VarDecl` (marked
    /// [`var_marks::TermMark::Readonly`]) alone, declared in the enclosing
    /// scope. As an expression it is the term's value. One that binds a
    /// container is a [`Stmt::BindGroup`]. Built only by
    /// [`sigilless_decl::term_decl_group`] (ADR-21128).
    TermDeclGroup(Vec<Stmt>),
    /// A written `.=` declaration, `my T $x .= m(...)` / `my $x .= m(...)`,
    /// lowered: the one declaration `my T $x = T.m(...)`, or the untyped
    /// `my $x; $x = $x.m(...)`, then the postfix chain if any. Declared in
    /// the enclosing scope. Built only by [`method_assign_decl::expand`]
    /// (ADR-21128).
    MethodAssignGroup(Vec<Stmt>),
    /// A `while`/`until` loop whose condition is a bare declaration with no
    /// initializer, `until my $done { ... }`, lowered: the hoisted `VarDecl`,
    /// then the `While` that re-reads the variable as its condition. Declared
    /// in the enclosing scope, so the variable persists across iterations.
    /// Built only by [`loop_cond_decl::expand`] (ADR-21128).
    LoopCondDeclGroup(Vec<Stmt>),
    /// Attribute declarations written as one statement, lowered flat: the
    /// `HasDecl`s of `has ($.a, $.b)` / `has Int $.a: has Str $.b`, or one
    /// `HasDecl` and its compound initializer (`has $!g //= 5`). Built only
    /// by [`attribute_list::expand`] and [`attribute_list::compound`]
    /// (ADR-21128).
    AttributeDeclGroup(Vec<Stmt>),
    /// A variable declaration whose initializer is a compound assignment,
    /// `my $x *= 5`, lowered: the declaration (with its default value), then
    /// the assignment of the compound value to it. Declared in the enclosing
    /// scope. Built only by [`decl_compound_assign::expand`] (ADR-21128).
    DeclCompoundGroup(Vec<Stmt>),
    /// A package-like declaration with a header, `class C:ver<1> is export
    /// { }`, lowered: the `__MUTSU_SET_META__` setters of its adverbs, the
    /// declaration, then its `__MUTSU_EXPORT_TYPE__` registration. Built only
    /// by [`package_header::wrap`]; read by [`package_header::declaration`]
    /// and [`package_header::unwrap`] (ADR-21128).
    PackageHeaderGroup(Vec<Stmt>),
    /// Opens the region of a loop iteration whose early exit runs the loop's
    /// exit phasers; closed by the matching [`Stmt::LoopExitGuardEnd`] later in
    /// the same statement list. Emitted only by `expand_loop_phasers`.
    ///
    /// The guarded statements stay flat siblings between the two markers (not
    /// nested in this variant) so every analysis that walks the loop body sees
    /// them exactly as before. When a `next`/`last`/`redo`/`return` signal
    /// unwinds out of the region -- raised directly in the body, inside a
    /// `try`, or by a closure the body called -- the VM runs `next_ph` (only for
    /// a `next` that targets this loop, per `label`) and then `exit_ph`, and
    /// re-raises the signal. Both lists are copies of phaser bodies that also
    /// stay in the tree on the loop's normal-completion path.
    ///
    /// `body_handles`: the loop body has a `CATCH` or a `CONTROL` of its own.
    /// An iteration it ends is over like any other, so `next_ph` runs, after
    /// `exit_ph`.
    ///
    /// `leave_first`: a `next` runs `exit_ph` before `next_ph`, as rakudo does
    /// in a `while`, `until`, `repeat` or C-style `loop` whose body has no
    /// `UNDO` and whose values nobody collects. A `for` runs `next_ph` first.
    LoopExitGuard {
        label: Option<String>,
        body_handles: bool,
        leave_first: bool,
        next_ph: Vec<Stmt>,
        exit_ph: Vec<Stmt>,
    },
    /// Closes the innermost open [`Stmt::LoopExitGuard`] region.
    LoopExitGuardEnd,
    If {
        cond: Expr,
        then_branch: Vec<Stmt>,
        else_branch: Vec<Stmt>,
        /// Optional binding variable: `if EXPR -> $var { }`
        binding_var: Option<String>,
        /// True when this `If` is the lowering of a postfix `if`/`unless`
        /// statement modifier rather than a source `if BLOCK`. A modifier
        /// introduces no block, so its "branch" is not a block literal the
        /// enclosing scope re-clones — a `state` in it belongs to the enclosing
        /// block and must NOT restart per execution
        /// (`sub f { state $n = 0 if 1; ++$n }` counts 1, 2, 3 across calls).
        /// Mirrors `Stmt::For` / `Stmt::Given`'s flag of the same name.
        is_statement_modifier: bool,
        /// True when the source keyword was `unless`, i.e. `cond` holds the
        /// parser's synthetic `!` wrapper around the written condition and
        /// `else_branch` is necessarily empty (rakudo rejects `unless`/`else`
        /// at compile time). Carries no execution meaning — `unless X` and
        /// `if !X` run identically — but raku models them as different nodes
        /// (`RakuAST::Statement::Unless` vs `::If`), so the RakuAST converter
        /// needs the source keyword back. Mirrors `Stmt::While::is_until`.
        is_unless: bool,
        /// Set when this `If` is the lowering of a `with` / `without` /
        /// `orwith` BLOCK form rather than a source `if`. The desugar is lossy:
        /// `with X { BODY }` becomes
        /// `if (my $tmp = X).defined { given X { BODY } }`, which a
        /// hand-written conditional of the same shape also produces, and the
        /// synthetic temp's *name* is not a sound discriminator (a program may
        /// declare one). The RakuAST converter reads it to render
        /// `Statement::With` / `::Without` / `::Orwith`; the compiler reads it
        /// to tell an `elsif` / `orwith` clause from an `else` block that holds
        /// one `if` ([`is_chain_clause`]). Sibling of `is_unless`.
        #[serde(default)]
        with_kind: Option<WithBlockKind>,
    },
    While {
        cond: Expr,
        body: Vec<Stmt>,
        label: Option<String>,
        /// True when this `While` is the lowering of a postfix `while`/`until`
        /// statement modifier rather than a source `while COND BLOCK`. A
        /// modifier introduces no block of its own, so (ADR-0048 D4) its
        /// "body" placeholders are the enclosing block's own parameters:
        /// `sub f { say "$^a" while $i++ < 2 }; f(7)` prints 7 twice, not the
        /// condition. Mirrors `Stmt::If` / `Stmt::For` / `Stmt::Given`'s flag
        /// of the same name.
        is_statement_modifier: bool,
        /// True when the source keyword was `until`, i.e. `cond` is the
        /// parser's synthetic `!` wrapper around the written condition.
        /// ADR-0048 D4 supplies the *written* condition's value to the body
        /// (`until False { $^c }` binds `False`, raku prints `False`), so the
        /// placeholder bind has to see through that wrapper — and only for a
        /// real `until`, never for a hand-written `while !$x`, whose supplied
        /// value really is the negation.
        is_until: bool,
        /// True for a `while` / `until` written as a term in parentheses
        /// (`(while COND { ... })`), as opposed to `do while ...`. Both are the
        /// same `Expr::DoStmt`; rakudo renders the bare one as the statement
        /// inside the parentheses, with no `do` prefix. The compiler ignores it.
        is_bare_term: bool,
    },
    Loop {
        init: Option<Box<Stmt>>,
        cond: Option<Expr>,
        step: Option<Expr>,
        body: Vec<Stmt>,
        repeat: bool,
        label: Option<String>,
        /// `repeat { ... } until COND`: as for [`Stmt::While::is_until`],
        /// `cond` holds the parser's synthetic `!` wrapper and ADR-0048 D4
        /// binds the written condition's value.
        is_until: bool,
        /// True for a `loop` / `repeat` written as a term in parentheses
        /// (`(loop { ... })`), as opposed to `do loop ...`; see
        /// [`Stmt::While::is_bare_term`]. The compiler ignores it.
        is_bare_term: bool,
    },
    React {
        body: Vec<Stmt>,
        /// Written with a statement rather than a block (`react whenever S
        /// { … }`, `react foo`): `body` is then that one statement, and
        /// RakuAST's `StatementPrefix::React` holds it directly.
        #[serde(default)]
        blorst: bool,
    },
    Whenever {
        supply: Expr,
        /// The pointy block's parameter names (`whenever $s -> $x { }`), in
        /// the same shape as `Expr::AnonSubParams::params`; empty for a bare
        /// block (whose first placeholder, if any, becomes the parameter).
        params: Vec<String>,
        /// The pointy block's full signature, as parsed by the ordinary
        /// pointy-block parser (types, sub-signatures, optional params).
        /// Empty for a single untyped `-> $x`, exactly like `Expr::Lambda`.
        param_defs: Vec<ParamDef>,
        body: Vec<Stmt>,
    },
    Last(Option<String>),
    Next(Option<String>),
    Redo(Option<String>),
    Proceed,
    Succeed,
    /// `done` — terminate the innermost react event loop
    ReactDone,
    /// The `supply { ... }` desugar's own terminator for a bare `done`
    /// (`src/parser/primary/ident/supply.rs`): ends just the synchronous
    /// execution of the enclosing on-demand body/whenever closure, never a
    /// routine-level `return`. Kept distinct from both `Return` (so it can't
    /// be mistaken for a user `return` and mis-target an enclosing method,
    /// see `todo/tickets/supply-done-in-method-supply-block-escapes-as-cx-return.md`)
    /// and `ReactDone` (so it never terminates an *enclosing* react loop).
    SupplyBodyDone,
    Given {
        topic: Expr,
        body: Vec<Stmt>,
        /// True for postfix statement-modifier `STMT given EXPR`. Unlike the
        /// block form, a modifier does not introduce a lexical scope.
        is_statement_modifier: bool,
        /// Which source keyword produced this `Given`, when it was not `given`
        /// itself. `STMT with X` and `STMT without X` desugar to
        /// `given X { if $_.defined { STMT } }` (negated for `without`), which
        /// is exactly the shape a hand-written `(STMT if $_.defined) given X`
        /// produces -- so without this marker the source keyword is
        /// unrecoverable. Only the RakuAST converter reads it; execution
        /// treats every `Given` alike. Mirrors `Stmt::If`'s `is_unless` and
        /// `Stmt::While`'s `is_until`.
        with_kind: Option<GivenWithKind>,
    },
    When {
        cond: Expr,
        body: Vec<Stmt>,
        /// True for the postfix `STMT when COND` spelling. Rakudo lowers that
        /// modifier to a plain conditional (`COND.ACCEPTS($_) ?? STMT !! Nil`),
        /// so it is NOT a `when` *clause*: it never abandons the enclosing
        /// block on a match, and — the observable difference this flag exists
        /// for — a `proceed` raised inside it is not consumed by it but keeps
        /// unwinding to the nearest real `when` clause. mutsu builds the
        /// modifier as a synthetic `Given { is_statement_modifier: true }`
        /// wrapping this `When` so the match's `succeed` still has a catcher;
        /// this flag stops the `When` itself from swallowing a `proceed`.
        is_statement_modifier: bool,
    },
    Default(Vec<Stmt>),
    Die(Expr),
    Fail(Expr),
    Catch(Vec<Stmt>),
    Control(Vec<Stmt>),
    /// `DOC <phaser>` (e.g. `DOC INIT { ... }`): the phaser runs only under
    /// `--doc` and is a no-op in an ordinary run, as in rakudo.
    DocPhaser(Box<Stmt>),
    /// `take` / `take-rw`, or the value of one iteration of a collecting loop
    /// (see [`TakeKind`]).
    Take(Expr, TakeKind),
    Goto(Expr),
    Label {
        name: String,
        stmt: Box<Stmt>,
    },
    EnumDecl {
        name: Symbol,
        variants: Vec<(String, Option<Expr>)>,
        /// The original variant-body spelling for the RakuAST boundary.
        #[serde(default = "default_enum_variant_form")]
        variant_form: EnumVariantForm,
        is_export: bool,
        /// Export tags declared by `is export`, or empty for an untagged enum.
        #[serde(default)]
        export_tags: Vec<String>,
        /// Whether declared with an explicit `my` scope (lexical). A `my enum`
        /// is private to its enclosing scope and, unlike a default our-scoped
        /// enum, is allowed inside a role body.
        is_my: bool,
        /// Base type constraint (e.g., `my Str enum ...` has base_type = Some("Str"))
        base_type: Option<String>,
        /// Roles composed by a `does Role` clause on the declaration
        /// (`enum Flags does Weird (A => 1)`), in declaration order.
        roles: Vec<String>,
        /// The `is` traits but `is export` (`enum E is foo <a b>`), each
        /// handed to a user `trait_mod:<is>` with the enum's type object.
        #[serde(default)]
        custom_traits: Vec<(String, Option<Expr>)>,
        /// The block of a `will complain BLOCK` clause ([`will_complain`]).
        #[serde(default)]
        complaint: Option<Box<Expr>>,
        /// Language version active when this enum was declared (e.g., "6.c", "6.d", "6.e")
        language_version: String,
        /// Stable per-declaration-site id, exactly as `ClassDecl::decl_id`: a
        /// `my enum` whose name is another type's already is stored under
        /// `Name\u{0}<decl_id>`, so it does not replace that type.
        #[serde(with = "crate::ast::decl_id_serde")]
        decl_id: u64,
        /// Where the name was written (ADR-10723 Stage 2); `None` for a
        /// declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::TypeDeclSpans>>,
    },
    ClassDecl {
        name: Symbol,
        name_expr: Option<Expr>,
        parents: Vec<String>,
        class_is_rw: bool,
        is_hidden: bool,
        is_lexical: bool,
        hidden_parents: Vec<String>,
        does_parents: Vec<String>,
        repr: Option<String>,
        body: Vec<Stmt>,
        /// Language version active when this class was declared (e.g., "6.c", "6.d", "6.e")
        language_version: String,
        /// Custom `is` traits with optional arguments, dispatched via `trait_mod:<is>`
        custom_traits: Vec<(String, Option<Expr>)>,
        /// Whether this class was declared with `unit class` (file-scoped body)
        is_unit: bool,
        /// Declared with the `native` declarator (`native long is Int is ctype<long> { }`):
        /// a package declarator peer to `class`, which alone may carry the native-type traits.
        #[serde(default)]
        is_native: bool,
        /// The export tags of an `is export` class whose export has no statement of
        /// its own: a lexical `my class ... is export`, or `unit class A::B::C is export`
        /// (published under its short name). A module loader or a role body that cannot
        /// see an export statement reads them from here.
        #[serde(default)]
        export_tags: Option<Vec<String>>,
        /// How the declaration was written, where the written form is not a trait.
        #[serde(default)]
        marks: PackageMarks,
        /// Whether the trailing `Grammar` entry in `parents` was supplied
        /// implicitly, because a `grammar` declarator carried no `is` clause.
        /// A later `also is Parent` in the body replaces it rather than adding a
        /// second parent: Rakudo linearizes `grammar G { also is Base }` exactly
        /// like `grammar G is Base { }` (`G, Base, ...`), and keeping both would
        /// make the C3 merge inconsistent whenever `Base` itself is a grammar.
        #[serde(default)]
        implicit_grammar_parent: bool,
        /// True when the source used the `grammar` declarator. It must not be
        /// inferred from the synthesized `Grammar` parent.
        #[serde(default)]
        is_grammar: bool,
        /// Stable per-declaration-site id (parse-time assigned, non-zero) used to
        /// distinguish same-named lexical (`my`) classes in different scopes.
        /// 0 means "no stable site" (a runtime-synthesized node).
        ///
        /// Not serialized -- an id is only unique within the process that
        /// minted it -- but a node read back from the precompilation cache
        /// mints a fresh one, exactly as re-parsing the source would. It used
        /// to come back as 0, so a module's `my class` was registered under
        /// its mangled storage name when the module was parsed and under the
        /// bare name on every cache hit: the warm/cold divergence
        /// `crate::precomp`'s module docs warn about (#9733).
        #[serde(with = "crate::ast::decl_id_serde")]
        decl_id: u64,
        /// Parsed argument expressions for a bracketed `is`/`does`/`hides`
        /// parent (`is Parent[Args]`), keyed by the full concatenated parent
        /// string that also appears in `parents`/`does_parents`/
        /// `hidden_parents` (ADR-0019 D4-1). An entry is present only when
        /// the bracket content parsed cleanly as a comma-separated
        /// expression list; the concatenated string in the other fields
        /// remains the sole authoritative source for the parent name/
        /// registry key either way — this is a purely additive capture with
        /// no consumer yet (D4-2/D4-3).
        #[serde(default)]
        parent_args: Vec<(String, Vec<Expr>)>,
        /// Parent names contributed by an `also is Parent` statement in the
        /// class *body* rather than by the declaration header. Rakudo applies
        /// `also is` at its position in the body, so such a parent can become
        /// resolvable only once the body has run -- it may be brought in by a
        /// `use` inside the body, or be a class the body itself declares.
        /// These names also appear in `parents`; this vector marks which of
        /// them may be deferred past the body instead of raising
        /// X::Inheritance::UnknownParent before the body has had a chance to
        /// introduce them.
        #[serde(default)]
        body_parents: Vec<String>,
        /// Where the name and block were written (ADR-10723 Stage 2); `None`
        /// for a declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::PackageSpans>>,
    },
    HasDecl {
        name: Symbol,
        is_public: bool,
        default: Option<Expr>,
        handles: Vec<HandleSpec>,
        /// The written term of each `handles` clause (`<a b>`, `'x'`, `*`),
        /// in source order, kept so RakuAST can render `Trait::Handles` as
        /// written. Empty when a clause's spelling is one
        /// `parser::handle_specs_from_term` does not rebuild `handles` from;
        /// only the RakuAST converter reads it.
        #[serde(default)]
        handles_terms: Vec<Expr>,
        is_rw: bool,
        is_readonly: bool,
        type_constraint: Option<String>,
        /// The written key type of a hash attribute, kept separately from
        /// its optional value type until the compiled attribute descriptor.
        #[serde(default)]
        hash_key_type: Option<String>,
        /// The parsed inline subset term of a hash key type, when its source
        /// spelling is an anonymous subset such as `subset :: of Str where …`.
        /// `hash_key_type` remains the runtime source form; this tree lets
        /// RakuAST preserve the actual predicate and `Type::Subset` node.
        #[serde(default)]
        hash_key_type_expr: Option<Box<Expr>>,
        /// Type smiley: "D", "U", or "_" (from `Int:D`, `Int:U`, `Int:_`)
        type_smiley: Option<String>,
        /// `is required` trait: None = not required, Some(None) = required,
        /// Some(Some(reason)) = required with reason string
        is_required: Option<Option<String>>,
        /// The reason of `is required(...)` when it is no constant string
        /// (`is required("x $y")`): a `BEGIN` of the written expression, run
        /// when the class is composed, as rakudo runs a trait argument at
        /// compile time (#23015). `is_required` keeps its source text.
        #[serde(default)]
        required_reason: Option<Box<Expr>>,
        /// Sigil of the attribute: '$', '@', or '%'
        sigil: char,
        /// Optional `where` constraint expression
        where_constraint: Option<Box<Expr>>,
        /// `has $x` (no twigil) creates an alias: `$x` → `$!x` inside the class
        is_alias: bool,
        /// `HAS Type $.x` — NativeCall's *embedded* attribute declarator. The
        /// member's storage is inlined into the enclosing `is repr('CStruct')`
        /// / `'CPPStruct'` class instead of being held as a pointer to it.
        /// `false` for an ordinary `has`.
        is_embedded: bool,
        /// `our $.x` — package-scoped class attribute (shared across instances)
        is_our: bool,
        /// `my $.x` — lexically-scoped class attribute (shared across instances)
        is_my: bool,
        /// `is default(expr)` trait — the value to restore when Nil is assigned.
        /// When set, this value should be used both as the default for `.VAR.default`
        /// and as the restore value when Nil is assigned to the attribute.
        /// Distinct from `default` which may be an explicit `= expr` initializer.
        is_default: Option<Expr>,
        /// `is Type` trait — container type for `@`/`%` attributes (e.g. `is Buf`, `is BagHash`)
        is_type: Option<String>,
        /// `is DEPRECATED` message: None = not deprecated, Some("") = deprecated without message,
        /// Some(msg) = deprecated with custom message.
        deprecated_message: Option<String>,
        is_built: Option<BuiltTrait>,
        /// Unknown traits: list of `(kind, name, arg)` tuples for unknown trait
        /// applications (e.g., `is bar` -> `("is", "bar", None)`, `is doc('x')` ->
        /// `("is", "doc", Some(<'x'>))`, `will bar` -> `("will", "bar", None)`).
        /// If a user-defined `trait_mod:<is>` can handle the trait it is dispatched
        /// to that sub at class registration; otherwise this causes an
        /// `X::Comp::Trait::Unknown` error.
        unknown_traits: Vec<(String, String, Option<Expr>)>,
        /// `default` was written with `:=`, not `=`. Only a CLASS-LEVEL
        /// attribute (`our @.x := @c` / `my @.x := @c`) can be bound —
        /// `has @.x := ...` is "Cannot use := to initialize an attribute" in
        /// rakudo — and the two spellings mean different things: a bind makes
        /// the accessor hand back the very container on the right, while `=`
        /// is an assignment and must copy it (#8150).
        #[serde(default)]
        default_is_bind: bool,
        /// `default` is the value the parser synthesizes for a typed scalar
        /// with no initializer (`has Int $.x` -> `Int`, `has int $.n` -> `0`),
        /// not one the source wrote. Construction stores it as the slot's
        /// seed, so `nqp::attrinited` keeps reporting the attribute as not
        /// initialized (ADR-0121 D4).
        #[serde(default)]
        default_is_seed: bool,
        /// `default` is the value of an `is default(EXPR)` trait, which a
        /// scalar attribute with no initializer also starts with; the source
        /// wrote no `= EXPR`.
        #[serde(default)]
        default_is_trait: bool,
        /// The traits in the order they were written (`ast::attr_trait`); the
        /// other trait fields keep what each says, not where it stood.
        #[serde(default)]
        trait_order: Vec<attr_trait::AttrTrait>,
    },
    MethodDecl {
        /// Compiler-owned correspondence between a Method initializer and
        /// its declaration prototype. Source trees keep this absent.
        value_prototype: Option<Symbol>,
        name: Symbol,
        name_expr: Option<Expr>,
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        body: Vec<Stmt>,
        multi: bool,
        is_rw: bool,
        /// `is raw` trait. Together with `is_rw` and a `return-rw` in the body
        /// this forms the one rw-capability oracle a method is asked about
        /// (`Interpreter::method_is_rw_capable`, ADR-0067 slice 2) — the same
        /// rule `FunctionDef` already states for a `sub`.
        is_raw: bool,
        is_private: bool,
        is_our: bool,
        is_my: bool,
        /// True for `submethod` declarations (not inherited, but dispatched on own class).
        /// Distinct from `is_my` which means `my method` (lexical, not in method table).
        is_submethod: bool,
        return_type: Option<String>,
        /// `is default` trait for multi dispatch tie-breaking.
        is_default_candidate: bool,
        /// `is DEPRECATED` message (None = not deprecated)
        deprecated_message: Option<String>,
        /// `handles` specifications on this method: when set, this method acts
        /// as a delegator source. For each spec, a forwarder method is
        /// synthesized at class-registration time that calls
        /// `self.<this-method>.<exposed>(|args)`.
        handles: Vec<HandleSpec>,
        /// Custom `is` traits (non-builtin trait names) with optional argument expression
        custom_traits: Vec<(String, Option<Expr>)>,
        /// `is hidden-from-backtrace`, a field of the declaration so that it is
        /// not a `custom_traits` entry a user `trait_mod:<is>` could see.
        is_hidden_from_backtrace: bool,
        /// `is export` on the method: when a class/role is imported, exported
        /// methods are made available as their sub-form (e.g. operator subs).
        is_export: bool,
        export_tags: Vec<String>,
        /// For a method hoisted out of a nested block of the package body, the
        /// per-body index its in-block `Stmt::NestedMethodCapture` files the
        /// block's lexical capture under.
        #[serde(default)]
        nested_capture_index: Option<u32>,
        /// The variables declared by the blocks and routines around such a
        /// method, inside the package body.
        #[serde(default)]
        nested_capture_names: Vec<String>,
        /// Those of `nested_capture_names` that are routines (`f` of a `sub f`).
        #[serde(default)]
        nested_capture_subs: Vec<Symbol>,
        /// Where the name, signature and block were written (ADR-10723
        /// Stage 2); `None` for a declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::RoutineSpans>>,
    },
    RoleDecl {
        name: Symbol,
        type_params: Vec<String>,
        type_param_defs: Vec<ParamDef>,
        is_export: bool,
        export_tags: Vec<String>,
        body: Vec<Stmt>,
        /// Whether this role was declared with `is rw` or `also is rw`
        is_rw: bool,
        /// True for a `my role`: lexically scoped, installed in no package
        /// stash (the field `ClassDecl::is_lexical` is for a class).
        is_lexical: bool,
        /// Language version active when this role was declared (e.g., "6.c", "6.d", "6.e")
        language_version: String,
        /// Custom `is` traits with optional arguments, dispatched via `trait_mod:<is>`
        custom_traits: Vec<(String, Option<Expr>)>,
        /// Stable per-declaration-site id, exactly as `ClassDecl::decl_id`: a
        /// `my role` is stored under `Name\u{0}<decl_id>` so two same-named
        /// lexical roles in different scopes keep their own identity
        /// (ADR-0047 P1, #9894). 0 means "no stable site".
        #[serde(with = "crate::ast::decl_id_serde")]
        decl_id: u64,
        /// Where the name and block were written (ADR-10723 Stage 2); `None`
        /// for a declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::PackageSpans>>,
        /// How the declaration was written, where the written form is not a trait.
        #[serde(default)]
        marks: PackageMarks,
    },
    DoesDecl {
        name: Symbol,
        /// Parsed argument expressions for a bracketed role application
        /// (`does Role[Args]`), if the bracket content parsed cleanly as a
        /// comma-separated expression list (ADR-0019 D4-1). `name` (which
        /// carries the full `Role[Args]` string) remains the sole
        /// authoritative source for the role name/registry key either way —
        /// purely additive, no consumer yet (D4-2/D4-3/D7-3).
        #[serde(default)]
        args: Option<Vec<Expr>>,
        /// This synthetic statement came from an `is Parent` clause on a role
        /// header rather than from `does Parent`. Raku decides `is Foo` from
        /// whether `Foo` names a known type, never from its capitalisation, so
        /// an unknown `is` name is a custom `trait_mod:<is>` trait; an unknown
        /// `does` name is a typo. The two spellings are otherwise folded into
        /// the same statement, so without this flag the role path cannot tell
        /// them apart (#8100).
        #[serde(default)]
        from_is: bool,
        /// Written as an `also does Role;` statement in the body, rather than
        /// folded in from the declaration header. RakuAST renders the two
        /// spellings differently (`Statement::Also` vs a header `Trait::Does`).
        #[serde(default)]
        also: bool,
    },
    TrustsDecl {
        name: Symbol,
    },
    AugmentClass {
        name: Symbol,
        body: Vec<Stmt>,
        /// Roles composed onto the augmented type via `does Role` on the augment
        /// declaration itself (`augment class Str does Rotate { }`). Their methods
        /// are mixed into the existing (builtin or user) class.
        does_roles: Vec<Symbol>,
        /// The package declarator the source wrote (`augment class ...`).
        kind: AugmentKind,
    },
    SubsetDecl {
        name: Symbol,
        base: String,
        /// Whether the source wrote the base type (`subset S of Int`, `my Int
        /// subset S`) or left it out, in which case `base` holds the implied
        /// `Any`. Semantically the two are the same, but they are *different
        /// declarations* to raku's own model layer: `.AST` renders an explicit
        /// base as a `Trait::Of` entry and an implied one as no `traits` field
        /// at all, so collapsing them here would make the RakuAST converter
        /// invent a trait the source never wrote.
        #[serde(default)]
        base_is_explicit: bool,
        predicate: Option<Expr>,
        version: String,
        is_export: bool,
        export_tags: Vec<String>,
        /// Non-builtin `is` traits (`subset S is foo of T`), each handed to a
        /// user `trait_mod:<is>` with the subset's type object after it is
        /// registered. `is export` is a field of the declaration instead.
        #[serde(default)]
        custom_traits: Vec<(String, Option<Expr>)>,
        /// `my subset F ...` — lexically scoped: NOT reachable (nor
        /// registered) under the enclosing package's qualified name.
        is_my: bool,
        /// Stable per-declaration-site id, exactly as `ClassDecl::decl_id`: a
        /// `my subset` is stored under `Name\u{0}<decl_id>` so two same-named
        /// lexical subsets in different scopes keep their own identity
        /// (ADR-0047 P1). 0 means "no stable site" (a synthesized node).
        #[serde(with = "crate::ast::decl_id_serde")]
        decl_id: u64,
        /// Where the name and the `of` trait were written (ADR-10723
        /// Stage 2); `None` for a declaration nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::TypeDeclSpans>>,
    },
    /// A unit-level `BEGIN` of a `Str.AST` unit that already ran when the
    /// parser reached it (ADR-18342 D1, D3), with the values it left in the
    /// unit's top-level variables (by the compiler's name). The RakuAST view
    /// shows `begin`; lowering the tree writes `left` into those variables
    /// instead of running the phaser a second time.
    BeginRan {
        begin: Box<Stmt>,
        #[serde(skip)]
        left: Vec<(String, Literal)>,
        /// The value it gave, which a `BEGIN` used as a value (`{ BEGIN 42 }`)
        /// still gives where it stood (ADR-0134).
        #[serde(skip)]
        value: Option<Literal>,
    },
    /// The body of a module `BEGIN` that ran at the module's parse with an
    /// effect the precompilation entry cannot record (a stash binding, a
    /// metamodel call): ADR-21056 amendment A2. It stands alone in its
    /// `Stmt::Phaser`'s body. `body` is the phaser's body as written, which
    /// a compile from the cached tree emits, so a cache hit runs it again in
    /// the module's prologue. `replay` is what the parse-time run left in the
    /// module's variables, present only in the process whose parse ran it: a
    /// compile there emits it instead, so the phaser does not run twice, and
    /// is not written to the bytecode cache.
    BeginRanAtParse {
        body: Vec<Stmt>,
        #[serde(skip)]
        replay: Option<Vec<Stmt>>,
    },
    Phaser {
        kind: PhaserKind,
        body: Vec<Stmt>,
        /// Verbatim source text of a `PRE`/`POST` phaser's condition — the
        /// block including its braces (`{ $x ~~ Int }`), or the bare statement
        /// of the `PRE 0` form. `X::Phaser::PrePost.condition` is exactly this
        /// text, and its message quotes it ("Precondition '...' failed"), so it
        /// has to be captured while the source slice is still in hand. `None`
        /// for every other phaser kind, which has no condition.
        condition: Option<Symbol>,
        /// Source-order index of an `END` phaser, handed out by
        /// [`next_end_phaser_index`] as the parser walks past it. rakudo
        /// *installs* every END when its compunit is compiled, in source
        /// order, and runs them in reverse, so this index — not the order in
        /// which execution happens to reach the phaser — is what decides the
        /// exit-time run order (see `runtime::end_order`). It is also the key
        /// that lets the pre-registration pass (`runtime::end_phasers`)
        /// recognise, at run time, which already-installed phaser this node
        /// is. `None` for every non-`END` phaser and for the `END` nodes the
        /// runtime synthesises rather than parses.
        ///
        /// Not serialized: the precompilation cache would otherwise replay one
        /// process's index into another, where it names a completely different
        /// declaration. A module's ENDs are ordered by load order anyway, never
        /// by a main-compunit source index, so dropping it on a cache hit loses
        /// nothing.
        #[serde(skip)]
        end_index: Option<u32>,
        /// Where the phaser's block was written (ADR-10723 Stage 2); `None`
        /// for a statement-form phaser or one nobody wrote.
        #[serde(default)]
        spans: Option<Box<parsed::BlockSpans>>,
        /// Written over a bare statement (`NEXT $x++`) rather than a block:
        /// `body` is that one statement, and a `FIRST`/`NEXT`/`LAST` of this
        /// form shares the enclosing block's lexical scope.
        #[serde(default)]
        bare: bool,
        /// For a nested `BEGIN`: the block it was written in, as an id every
        /// `BEGIN` of that block shares (`begin_prologue::nested` assigns it,
        /// whether it lifts the phaser into the unit's prologue or not). A
        /// BEGIN-time `$*R.current-scope` answers that block (#17515). 0 at the
        /// unit's top level and for every other phaser.
        #[serde(default)]
        scope: u32,
    },
    ProtoDecl {
        /// Where its name, signature and block were written (ADR-10723
        /// Stage 2; `None` for a built or copied declaration).
        #[serde(default)]
        spans: Option<Box<parsed::RoutineSpans>>,
        name: Symbol,
        params: Vec<String>,
        param_defs: Vec<ParamDef>,
        return_type: Option<String>,
        body: Vec<Stmt>,
        is_export: bool,
        /// Tags on `is export(:TAG1, :TAG2)`; empty means the untagged
        /// `is export` (DEFAULT). Without this, `import_module` could never
        /// see a proto's real tags and treated every exported proto as
        /// DEFAULT-only, so `use Mod :some-tag` silently dropped a whole
        /// multi family whose proto was `is export(:some-tag, :ALL)`.
        export_tags: Vec<String>,
        custom_traits: Vec<String>,
        /// The same traits as `custom_traits` with their argument
        /// expressions (`is also<a b>`), index-aligned. A `proto method`'s
        /// traits dispatch to a user `trait_mod:<is>` exactly as a `method`'s
        /// do, and that needs the argument.
        #[serde(default)]
        trait_args: Vec<(String, Option<Expr>)>,
        /// `is hidden-from-backtrace` on a `proto method`.
        is_hidden_from_backtrace: bool,
        /// A copy of a nested-block `proto method` appended to the package body
        /// (`rakuast::nested_methods`); the written one stays in place.
        #[serde(default)]
        is_hoisted_copy: bool,
        /// True when declared as `proto method`/`proto submethod` (inside a
        /// class/role body). Such a proto registers a method-level proto body
        /// whose `{*}` dispatches to the matching multi method candidate,
        /// rather than a package-level proto sub.
        is_method: bool,
        /// True for `our proto sub`. The proto is the one *visible* name of a
        /// multi (its candidates are lexical), so `our` on it makes the whole
        /// routine a package symbol: `module M { our proto sub f(|) {*} }` puts
        /// `&f` in `M::` and `::('M::&f')` resolves.
        is_our: bool,
    },
    Let {
        name: String,
        index: Option<Box<Expr>>,
        value: Option<Box<Expr>>,
        is_temp: bool,
        undefine_first: bool,
        /// A *compound* element `temp` -- multi-level (`temp $s[1]<k>[1] = v`)
        /// or over a parenthesized container (`temp (@a)[0] = v`): `value` is
        /// then the whole element assignment (an `Expr::IndexAssign`), or the
        /// bare element (an `Expr::Index`) when nothing is assigned, and the
        /// element it names is what gets saved and restored -- `name` is only
        /// the base variable.
        nested_lvalue: bool,
    },
    /// `temp`/`let` over a method-call lvalue: `temp $obj.m = v`,
    /// `let Type.^meta = v`, a bare `temp $obj.m;`. What the call yields is
    /// saved and assigned back through the same rw call when the scope leaves
    /// (`temp`) or fails (`let`).
    TempMethodAssign {
        var_name: String,
        method_name: String,
        method_args: Vec<Expr>,
        /// The assigned value; `None` for a bare `temp $obj.m;`, which saves
        /// without assigning.
        value: Option<Expr>,
        /// `let` rather than `temp`: restored only when the scope fails.
        #[serde(default)]
        is_let: bool,
        /// The source was an attribute access (`$.x`) rather than a method
        /// call (`self.x`). Both save the same `self` slot at runtime.
        #[serde(default)]
        is_attribute: bool,
        /// The invocant is a type object (`temp Type.^meta = v`), not a
        /// variable: `var_name` is then the type's name and the old value is
        /// restored by a write-back rather than by a variable snapshot.
        #[serde(default)]
        type_invocant: bool,
        /// The invocant is an element, not a variable (`temp @a[0].n = v`,
        /// `temp %h<k>.n = v`): `var_name` is then empty and this expression
        /// names the object whose attribute is saved and restored (#16165).
        #[serde(default)]
        invocant_expr: Option<Box<Expr>>,
        /// The name of a call whose quoted name interpolates
        /// (`temp $obj."$m"() = v`): `method_name` is then empty.
        #[serde(default)]
        method_expr: Option<Box<Expr>>,
    },
    /// A construct the parser built in its RakuAST shape, kept only by a parse
    /// whose tree the RakuAST conversion reads (ADR-10723 Stage 2,
    /// [`parsed`]). Every other parse lowers it where it is built, so the
    /// compiler never sees one.
    Ast(Box<parsed::ParsedStmt>),
    /// Set the current source line number (for deprecation tracking, etc.).
    /// The span is the byte range of the statement that follows in the unit's
    /// source, which is what its RakuAST `origin` answers (ADR-10723 §4).
    SetLine(i64, SrcSpan),
    /// The `use trace` pragma's per-statement hook: write
    /// `"<id> (<file> line <line>)\n<source>\n"` to the process's stderr just
    /// before the statement that follows it runs. A *sibling* of the traced
    /// statement rather than a wrapper around it, so declarations the
    /// statement makes stay at the top level of their statement list where the
    /// hoisting scans look for them. `id` is rakudo's per-compunit
    /// statement-attempt counter (see `parser::stmt::trace`), `line` the
    /// statement's start line and `source` its text, both fixed at parse time;
    /// the file name is the compilation unit's, known to the compiler.
    Trace {
        id: u32,
        line: i64,
        source: String,
    },
    Expr(Expr),
}

/// Where a statement sits in its compilation unit's source: the half-open
/// *byte* range `from..to` the parser consumed for it, leading whitespace and
/// the terminating `;` excluded (ADR-10723 §4, "Source positions"). The RakuAST
/// layer turns it into the character range Rakudo's `RakuAST::Origin` answers.
///
/// `NONE` marks a statement the parser could not place in the unit's source (a
/// marker synthesized for a lambda, text copied out of a heredoc): its origin
/// falls back to the start of its line.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct SrcSpan {
    pub from: u32,
    pub to: u32,
}

impl SrcSpan {
    /// No span recorded.
    pub const NONE: SrcSpan = SrcSpan {
        from: u32::MAX,
        to: u32::MAX,
    };

    /// The span of `from..to`, or `NONE` when an offset does not fit.
    // Cost: O(1).
    pub fn new(from: usize, to: usize) -> SrcSpan {
        match (u32::try_from(from), u32::try_from(to)) {
            (Ok(from), Ok(to)) if from != u32::MAX && to != u32::MAX => SrcSpan { from, to },
            _ => SrcSpan::NONE,
        }
    }

    /// Whether a range was recorded.
    // Cost: O(1).
    pub fn is_some(self) -> bool {
        self != SrcSpan::NONE
    }
}

/// A span never takes part in a statement's identity: two bodies that differ
/// only in where they were written are the same routine body (see
/// [`function_body_fingerprint`]), exactly as before spans existed.
impl Hash for SrcSpan {
    fn hash<H: Hasher>(&self, _state: &mut H) {}
}

impl Default for SrcSpan {
    fn default() -> Self {
        SrcSpan::NONE
    }
}

impl Stmt {
    /// [`Stmt::expr_constant`] as a literal (a host value as a host literal).
    #[inline]
    pub fn expr_constant_literal(&self) -> Option<Literal> {
        match self {
            Stmt::Expr(e) => e.constant_literal(),
            _ => None,
        }
    }

    /// The statements of a scopeless wrapper the parser builds (the lowering
    /// of `my ($a, $b) = ...`, say), which belong to the enclosing scope.
    // Cost: O(1).
    pub fn scopeless_body(&self) -> Option<&[Stmt]> {
        match self {
            sequence!(body) => Some(body),
            _ => None,
        }
    }

    /// The statements of a scopeless wrapper, for rewriting them in place
    /// without changing which desugaring holds them.
    // Cost: O(1).
    pub fn sequence_mut(&mut self) -> Option<&mut Vec<Stmt>> {
        match self {
            sequence!(body) => Some(body),
            _ => None,
        }
    }

    /// What `begin`, a `BEGIN` phaser that ran at parse time leaving `left`,
    /// stands for in the unit (ADR-18342 D3, D5). A bare `BEGIN my $x = EXPR`
    /// declares `$x` in the unit: it becomes that declaration with the value
    /// `EXPR` gave, so the expression does not run again. Any other `BEGIN`
    /// becomes [`Stmt::begin_replay`].
    // Cost: O(l), l = the values left.
    /// Whether `body` is only bindings of variables to literal containers:
    /// the replay a `BEGIN` that ran at parse time leaves, which the unit's
    /// declarations adopt (ADR-20414). No source spells a literal container,
    /// so no `BEGIN` the program wrote has this shape.
    // Cost: O(s), s = statements of `body`.
    pub fn is_begin_bind_replay(body: &[Stmt]) -> bool {
        !body.is_empty()
            && body.iter().all(|stmt| {
                matches!(
                    stmt,
                    Stmt::Assign {
                        expr: Expr::Literal(_) | Expr::Host(_),
                        op: AssignOp::Bind,
                        ..
                    }
                )
            })
    }

    /// The statements of `self` as the statement list it stands in holds
    /// them. A parse-time `BEGIN my ...`'s replay that starts with the
    /// bindings of the unit variables it reached
    /// (`begin_declares::declared_replay`) is two: a `BEGIN` of those
    /// bindings, then the blockless declaration. No source spells a literal
    /// container, so no `BEGIN` the program wrote has that shape. Any other
    /// statement is itself alone.
    // Cost: O(s), s = statements of a `BEGIN`'s body.
    pub fn into_list_members(self) -> Vec<Stmt> {
        let split = match &self {
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                bare: true,
                body,
                ..
            } if body.len() > 1 => Stmt::is_begin_bind_replay(&body[..body.len() - 1]),
            _ => false,
        };
        if !split {
            return vec![self];
        }
        let mut decl_phaser = self;
        let Stmt::Phaser { body: own, .. } = &mut decl_phaser else {
            unreachable!("checked above")
        };
        let declaration = own.split_off(own.len() - 1);
        let body = std::mem::replace(own, declaration);
        let binds = Stmt::Phaser {
            spans: None,
            kind: PhaserKind::Begin,
            body,
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        };
        vec![binds, decl_phaser]
    }

    pub fn ran_begin_replay(
        begin: &Stmt,
        left: &[(String, Literal)],
        value: Option<&Literal>,
    ) -> Stmt {
        if let Stmt::Phaser {
            bare: true, body, ..
        } = begin
            && let [Stmt::VarDecl { name, .. }] = body.as_slice()
            && let Some((_, value)) = left.iter().find(|(var, _)| var == name)
        {
            let mut decl = body[0].clone();
            if let Stmt::VarDecl {
                expr,
                has_initializer,
                ..
            } = &mut decl
            {
                *expr = value.clone().into_expr();
                // It holds what the `BEGIN` left, even without an initializer
                // of its own (`BEGIN my @log`).
                *has_initializer = true;
            }
            let mut phaser = begin.clone();
            if let Stmt::Phaser { body, .. } = &mut phaser {
                *body = vec![decl];
            }
            return phaser;
        }
        // `BEGIN my ($a, @b) = EXPR`: the declaration, assigned the values
        // its variables were left with, in their order.
        if let Stmt::Phaser {
            bare: true, body, ..
        } = begin
            && let [Stmt::Ast(node)] = body.as_slice()
            && let parsed::ParsedStmt::SignatureDecl(decl) = node.as_ref()
            && let Some(values) = decl
                .vars
                .iter()
                .map(|var| {
                    left.iter()
                        .find(|(name, _)| *name == var.name)
                        .map(|(_, value)| {
                            // An array element takes the elements it was left
                            // with, not the array as one item.
                            let value = match value.host() {
                                Some(host) if var.name.starts_with('@') => {
                                    host.object().list_slip().unwrap_or_else(|| value.clone())
                                }
                                _ => value.clone(),
                            };
                            value.into_expr()
                        })
                })
                .collect::<Option<Vec<_>>>()
        {
            let mut decl = decl.clone();
            if let Some(init) = &mut decl.init {
                init.rhs = Expr::ArrayLiteral(values);
            }
            let mut phaser = begin.clone();
            if let Stmt::Phaser { body, .. } = &mut phaser {
                *body = vec![Stmt::Ast(Box::new(parsed::ParsedStmt::SignatureDecl(decl)))];
            }
            return phaser;
        }
        // `BEGIN EXPR` whose expression declares plain variables (`(my $f =
        // ...)`): their declarations, holding what they were left with (#20166).
        if let Stmt::Phaser {
            bare: true, body, ..
        } = begin
            && let Some(decls) = begin_expr_decls::expression_declared_vars(body)
            && let Some(decls) = decls
                .into_iter()
                .map(|decl| {
                    let name = begin_expr_decls::decl_name(decl)?;
                    let (_, value) = left.iter().find(|(var, _)| var == name)?;
                    let mut decl = decl.clone();
                    if let Stmt::VarDecl {
                        expr,
                        has_initializer,
                        ..
                    } = &mut decl
                    {
                        *expr = value.clone().into_expr();
                        *has_initializer = true;
                    }
                    Some(decl)
                })
                .collect::<Option<Vec<_>>>()
        {
            let mut phaser = begin.clone();
            if let Stmt::Phaser { body, .. } = &mut phaser {
                *body = decls;
            }
            return phaser;
        }
        Stmt::begin_replay(left, value)
    }

    /// A `BEGIN` that writes `left` into its variables and then gives
    /// `value`: what a `BEGIN` that already ran leaves at run time (ADR-17558
    /// §7.17), an empty block when it leaves nothing. ADR-0134's
    /// lifting makes the writes the variables' static values and `value` the
    /// constant of its site.
    // Cost: O(l), l = the values left.
    pub fn begin_replay(left: &[(String, Literal)], value: Option<&Literal>) -> Stmt {
        if left.is_empty() && value.is_none() {
            return Stmt::Block(Vec::new());
        }
        let writes = left.iter().map(|(name, value)| Stmt::Assign {
            name: name.clone(),
            expr: value.clone().into_expr(),
            op: AssignOp::Assign,
            target_is_sigilless: false,
        });
        let given = value.map(|value| Stmt::Expr(value.clone().into_expr()));
        Stmt::Phaser {
            spans: None,
            kind: PhaserKind::Begin,
            body: writes.chain(given).collect(),
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        }
    }

    /// The written-traits record that opens a routine's body
    /// (`ast::routine_trait`): compiler-inert.
    pub fn is_routine_traits(&self) -> bool {
        matches!(self, Stmt::Ast(node) if matches!(node.as_ref(), parsed::ParsedStmt::RoutineTraits(_)))
    }

    /// A statement that exists for the program's diagnostics, not for what it
    /// computes: a source-line marker or a `use trace` hook. Code that
    /// recognises a body by its *shape* (a stub `{...}`, a dispatcher `{*}`)
    /// looks past these, which is what lets a pragma add them without changing
    /// what the body means.
    pub fn is_marker(&self) -> bool {
        matches!(self, Stmt::SetLine(..) | Stmt::Trace { .. }) || self.is_routine_traits()
    }
}

#[derive(Debug, Clone, Copy, Hash, serde::Serialize, serde::Deserialize)]
pub enum AssignOp {
    Assign,
    Bind,
    MatchAssign,
}

pub mod anon_state;
mod attribute_refinement;
pub mod block_return;
pub mod closure_literals;
pub mod compile_error;
pub mod compile_error_typed;
pub mod host_factory;
pub mod host_slot;
pub mod host_value;
pub mod lit_view;
pub mod literal;
pub mod origin_hash;
pub mod parse_failure;
pub mod regex_lit;
pub mod scalar_writes;
pub use host_value::HostValue;
pub use literal::{LitView, Literal};
pub mod atomic_op;
pub mod attr_trait;
pub mod attribute_list;
pub mod attribute_modifier;
pub(crate) mod bare_attributes;
pub mod begin_expr_decls;
pub mod bind_decl;
mod body_local_names;
pub mod call_result;
mod chains;
pub mod implicit_args;
pub mod outer_placeholders;
mod param_default_ref;
pub mod param_display;
mod replayable_default;
pub use param_default_ref::default_reads_earlier_param;
pub mod core_named_type;
pub mod decl_compound_assign;
pub mod decl_modifier;
pub mod decl_tail;
pub mod declared_root;
mod default_at_begin;
pub mod default_trait;
pub mod does_target;
pub mod dotty_assign;
pub(crate) mod element_writes;
mod enter_state;
pub mod first_tail;
pub mod flip_flop;
pub mod hash_type_arguments;
pub mod immediate_call;
pub mod inline_subset_term;
pub mod keyed_hash;
pub mod left_sigil;
pub mod loop_cond_decl;
mod lvalue;
pub mod method_assign_decl;
pub mod method_params;
pub mod method_sub_form;
pub mod modifier_decl_hoist;
mod negated_condition;
pub mod outer_topic;
pub mod package_header;
pub mod parsed;
mod placeholder_kind;
pub mod placeholder_names;
pub mod placeholders;
mod plain_dynamic_names;
pub mod prefix_phaser_decls;
pub mod repr_name;
pub mod role_our_scope;
pub mod routine_trait;
pub mod scope_labels;
pub mod shaped_decl;
pub mod sigilless_decl;
pub mod signature_bind;
pub mod signature_decl;
pub mod slurpy_elems;
pub mod spelled;
pub mod stable_hash;
pub mod statement_phasers;
pub mod stub;
mod stub_completion;
pub mod subscript_adverb;
pub mod temporize;
pub mod type_arg_decl;
pub mod var_does;
pub mod var_marks;
pub mod var_will;
mod whatever_decls;
mod where_match;
pub mod will_complain;
pub use signature_decl::{
    GroupTraits, ParamTrait, SignatureDecl, SignatureGroup, SignatureInit, SignatureVar,
    scope_statements,
};
pub mod attr_twigils;
pub mod block_slurpies;
pub mod regex_placeholders;
pub mod result_decont;
mod scope_members;
pub mod scope_scan;
pub mod stray_placeholders;
mod tail;
mod virtual_call;

pub use body_local_names::collect_all_my_decl_names;
pub use lvalue::{LvaluePeel, LvalueRoot, decl_target_var_name};
pub use placeholder_kind::{
    ArgSupply, blockless_start_body, is_blockless_prefix, is_loop_param_scope, start_block_body,
};
#[doc(hidden)]
pub use placeholder_kind::{PlaceholderBodyKind, placeholder_body_kind_expr};
#[doc(hidden)]
pub use placeholders::walk_stmt_placeholder_scope;
pub use placeholders::{
    collect_placeholders, collect_placeholders_shallow, collect_unattached_placeholders,
    collect_undeclared_placeholders, collect_where_assign_placeholders,
    implicit_placeholder_signature, implicit_slurpy_params, placeholder_params,
};
pub use replayable_default::default_is_replayable;
pub use scope_members::{scope_members, scope_members_mut};
pub use tail::{TailSkip, is_nil_valued_tail_phaser, last_value_stmt, last_value_stmt_index};
pub use virtual_call::first_virtual_call_in_expr;

/// The routine name the onlystar term `{*}` calls ([`Expr::onlystar_dispatch`]).
pub const ONLYSTAR_DISPATCH: &str = "__PROTO_DISPATCH__";

/// Whether a parameter name is one of the synthetic placeholders the parser
/// gives an *anonymous* parameter (`$`, `$?`, `@?`, `%?`, a bare `::T` capture,
/// a subsignature carrier). The parameter has no user-visible name, so both
/// `.gist` of a Signature and a binding error message have to render it the way
/// rakudo does -- as a bare sigil, or as `<anon>` -- never as the placeholder.
pub fn is_anonymous_param_name(name: &str) -> bool {
    name == "_capture"
        || name == TYPE_ONLY_PARAM
        // A bare `::T` / `::T:` capture carries a synthetic parameter name; the
        // parameter itself is anonymous, and rakudo renders it as a bare `$`.
        || name.starts_with(TYPE_CAPTURE_PREFIX)
        || name.starts_with("__ANON_STATE#")
        || name == "__ANON_OPTIONAL__"
        || name == PARENS_PARAM
        || name == "__ANON_ARRAY__"
        || name == "__ANON_HASH__"
        || name == "@__ANON_ARRAY__"
        || name == "%__ANON_HASH__"
}

/// Rakudo's name for an anonymous variable (`$`, `@`, `%`), which the parser
/// gives a placeholder name; `None` for any other expression.
// Cost: O(1).
pub fn anonymous_variable_name(expr: &Expr) -> Option<&'static str> {
    match expr {
        Expr::Var(n) if n.starts_with("__ANON_STATE#") => Some("unnamed $ variable"),
        Expr::ArrayVar(n) if n.starts_with("__ANON_ARRAY") => Some("unnamed @ variable"),
        Expr::HashVar(n) if n.starts_with("__ANON_HASH") => Some("unnamed % variable"),
        _ => None,
    }
}

impl Expr {
    /// [`Expr::constant_value`] as a literal: a host value becomes a host
    /// literal.
    #[inline]
    pub fn constant_literal(&self) -> Option<Literal> {
        match self {
            Expr::Literal(lit) => Some(lit.clone()),
            Expr::Host(host) => Some(Literal::from_host(host.clone())),
            _ => None,
        }
    }

    /// What the onlystar term `{*}` parses to: the `{*}` dispatch, resolved
    /// from the callers at run time (`Interpreter::resolve_onlystar`, #10746).
    pub fn onlystar_dispatch() -> Expr {
        Expr::Call {
            name: Symbol::intern(ONLYSTAR_DISPATCH),
            args: Vec::new(),
            listop: false,
        }
    }

    /// Whether this is the onlystar dispatch [`Expr::onlystar_dispatch`] builds.
    // Cost: O(1).
    pub fn is_onlystar_dispatch(&self) -> bool {
        matches!(self, Expr::Call { name, args, .. } if args.is_empty() && name.as_str() == ONLYSTAR_DISPATCH)
    }

    /// Whether this expression is one of the syntactic empty import lists
    /// accepted by `use Module Empty` and `use Module ()`.
    ///
    /// These forms still load the module, but do not run its export hook or
    /// import any of its exported symbols. Keep this deliberately narrow:
    /// an arbitrary expression that happens to evaluate to an empty list may
    /// still be meaningful input to a module's `EXPORT` routine.
    pub fn is_empty_import_list(&self) -> bool {
        match self {
            Expr::Literal(value) => {
                matches!(value.view(), crate::ast::LitView::Slip { empty: true })
            }
            Expr::Grouped(inner) => {
                matches!(inner.as_ref(), Expr::ArrayLiteral(items) if items.is_empty())
            }
            _ => false,
        }
    }

    /// A [`DoBlockOrigin::Desugar`] [`Expr::DoBlock`]: run `body`, yield its
    /// last value, introduce no scope.
    ///
    /// This is the constructor every parser/compiler desugar wants. A genuine
    /// source `do { ... }` writes the struct literal out instead, with
    /// [`DoBlockOrigin::SourceBlock`] — there are only a handful of those, and
    /// spelling them the verbose way keeps them greppable.
    pub fn desugar_block(body: Vec<Stmt>) -> Expr {
        Expr::DoBlock {
            body,
            label: None,
            origin: DoBlockOrigin::Desugar,
        }
    }

    /// Look through the parenthesization markers the parser records, returning
    /// the expression the source actually wrote inside the parentheses.
    ///
    /// The parser marks *every* `(...)` (see
    /// `parser::primary::container::paren::mark_parenthesized`), so a consumer
    /// that pattern-matches a shape must ask for the shape through this, not
    /// match `Expr` directly, unless it genuinely cares whether parentheses
    /// were written (junction chain flattening, list assignment, the Whatever
    /// freeze).
    ///
    /// It also looks through [`Expr::Spelled`]: the wrapper only records how
    /// the term was written, never what it is.
    pub fn peel_parens(&self) -> &Expr {
        let mut expr = self;
        loop {
            match expr {
                Expr::Grouped(inner) => expr = inner,
                Expr::Spelled(spelled) => expr = &spelled.expr,
                _ => return expr,
            }
        }
    }

    /// The bareword a term is, or `None` for any other expression.
    // Cost: O(1).
    pub fn as_bare_word(&self) -> Option<&str> {
        match self {
            Expr::BareWord(name) => Some(name),
            _ => None,
        }
    }

    /// The elements of a comma list: the items of an `ArrayLiteral`, or the
    /// expression itself as a one-element list.
    // Cost: O(1).
    pub fn comma_items(&self) -> &[Expr] {
        match self {
            Expr::ArrayLiteral(items) => items,
            other => std::slice::from_ref(other),
        }
    }

    /// The operand a postfix (`.method`, `[...]`, `++`, `(...)`) sits on in
    /// RakuAST: raku drops ONE level of the parentheses around it, so
    /// `(1, 2).elems` is the list itself and `((1, 2)).elems` keeps the inner
    /// parentheses. The empty `()` keeps its own (measured on 2026.09).
    // Cost: O(1).
    pub fn postfix_operand(&self) -> &Expr {
        match self {
            // A parenthesised positional pair (`(a => 1).List`) carries its
            // parentheses inside the `PositionalPair` marker; that is the level
            // raku drops.
            Expr::PositionalPair(inner) if matches!(inner.as_ref(), Expr::Grouped(_)) => {
                match inner.as_ref() {
                    Expr::Grouped(pair) => pair,
                    _ => unreachable!("guarded above"),
                }
            }
            Expr::Grouped(inner)
                if !matches!(inner.as_ref(), Expr::ArrayLiteral(items) if items.is_empty())
                    && !inner.is_modified_statement()
                    && !inner.is_bare_loop_term()
                    && !inner.is_statement_control() =>
            {
                inner
            }
            other => other,
        }
    }

    /// Whether this is a `while` / `until` written as a term without a `do`
    /// (`(while COND { ... }).m`). Like a modified statement, it is the content
    /// of the parentheses' semilist, so the parentheses stay.
    // Cost: O(1).
    pub fn is_bare_loop_term(&self) -> bool {
        matches!(
            self,
            Expr::DoStmt(stmt) if match stmt.as_ref() {
                Stmt::While { is_bare_term, .. } | Stmt::Loop { is_bare_term, .. } => *is_bare_term,
                Stmt::Ast(node) => node.is_bare_loop_term(),
                _ => false,
            }
        )
    }

    /// Whether this is a conditional or `for` / `given` statement written
    /// without `do` in expression position. `(for @a { }).join` keeps the
    /// parentheses: the statement is the content of a semilist.
    // Cost: O(1).
    pub fn is_statement_control(&self) -> bool {
        matches!(
            self,
            Expr::DoStmt(stmt) if match stmt.as_ref() {
                Stmt::For { .. }
                | Stmt::If { .. }
                | Stmt::Given { .. }
                | Stmt::Whenever { .. } => true,
                Stmt::Ast(node) => matches!(
                    node.as_ref(),
                    parsed::ParsedStmt::Conditional(_)
                        | parsed::ParsedStmt::Given { .. }
                        | parsed::ParsedStmt::For { .. }
                ),
                _ => false,
            }
        )
    }

    /// Whether this is a statement carrying a statement modifier
    /// (`EXPR for LIST`, `EXPR if COND`, `EXPR with TOPIC`) in expression
    /// position. `(EXPR for LIST).join` keeps the parentheses: the modified
    /// statement is the content of a semilist, not an operand.
    // Cost: O(1).
    pub fn is_modified_statement(&self) -> bool {
        matches!(
            self,
            Expr::DoStmt(stmt) if matches!(
                stmt.as_ref(),
                Stmt::Ast(node) if matches!(node.as_ref(), parsed::ParsedStmt::Modified(_))
            )
        )
    }
}

pub fn has_var_decl(stmts: &[Stmt], name: &str) -> bool {
    // A grouped declaration (`my ($a, $b) = ...`) is a statement group whose
    // declarations are in this same scope: look into the groups too, with
    // an explicit stack of statement lists.
    let mut pending: Vec<&[Stmt]> = vec![stmts];
    while let Some(list) = pending.pop() {
        for stmt in list {
            match stmt {
                Stmt::VarDecl {
                    name: decl_name, ..
                } if decl_name == name => return true,
                sequence!(inner) => pending.push(inner),
                _ => {}
            }
        }
    }
    false
}

/// Whether `stmts` reads the legacy argument array `@_`.
///
/// This is the ONE thing that makes a routine accept more positional arguments
/// than its signature names: rakudo refuses a surplus for `sub f { $^x }` but
/// allows it for `sub f { $^x; @_.elems }`, where the leftovers flow into `@_`.
/// Measured 2026-09-08 — and note that a `%_` read does NOT buy the same
/// leniency (`sub f { $^x; %_.elems }` called with three positionals dies),
/// because `%_` is about *named* arguments and has no bearing on positional
/// arity.
///
/// The scan is the ADR-0137 visitor shared with the signature-less-routine
/// case ([`implicit_args::auto_signature_uses`]): a nested
/// routine or package declaration binds its own `@_` and is not looked into.
/// It replaced a `format!("{stmts:?}")` probe, which recursed without bound
/// through a literal value holding a cyclic structure (an object whose
/// attribute refers back to it) and overflowed the stack.
// Cost: O(n), n = size of `stmts` outside nested routine declarations.
pub fn body_reads_args_array(stmts: &[Stmt]) -> bool {
    implicit_args::auto_signature_uses(stmts).0
}

/// Whether `stmts` reads the legacy named-argument hash `%_`.
///
/// Unlike `@_`, a `%_` read does not make a signature-less routine accept
/// surplus positional arguments. It does, however, require the implicit
/// named slurpy so that the block can observe named arguments passed to it.
/// Keep this separate from [`body_reads_args_array`] because the two legacy
/// aggregates have different call-arity semantics.
// Cost: O(n), n = size of `stmts` outside nested routine declarations.
pub fn body_reads_args_hash(stmts: &[Stmt]) -> bool {
    implicit_args::auto_signature_uses(stmts).1
}

/// The parameter a block without a signature takes for the `@_` or `%_` it
/// reads.
// Cost: O(1).
pub fn legacy_slurpy_param(name: &str) -> ParamDef {
    ParamDef {
        slurpy: true,
        block_param: true,
        ..ParamDef::blank(name.to_string())
    }
}

/// Create an `Expr::AnonSub` or `Expr::AnonSubParams` depending on whether
/// the block body contains placeholder variables (`$^a`, `$^b`, etc.).
pub fn make_anon_sub(stmts: Vec<Stmt>) -> Expr {
    let placeholders = collect_placeholders_shallow(&stmts);
    if placeholders.is_empty() {
        // A signature-less block has an implicit `*@_`/`*%_` when it reads
        // the corresponding legacy argument aggregate. Keep that distinction
        // from an explicitly empty `-> {}` signature, which still rejects
        // positional arguments.
        let uses_at_underscore = body_reads_args_array(&stmts);
        let uses_hash_underscore = body_reads_args_hash(&stmts);
        if uses_at_underscore || uses_hash_underscore {
            let legacy_params = [
                uses_at_underscore.then_some("@_"),
                uses_hash_underscore.then_some("%_"),
            ]
            .into_iter()
            .flatten()
            .map(str::to_string)
            .collect::<Vec<_>>();
            let mut param_defs: Vec<ParamDef> = legacy_params
                .iter()
                .map(|name| legacy_slurpy_param(name))
                .collect();
            slurpy_elems::mark_exposed_slurpies(&mut param_defs, &stmts);
            return Expr::AnonSubParams {
                params: legacy_params,
                param_defs,
                return_type: None,
                body: stmts,
                is_rw: false,
                is_raw: false,
                custom_traits: Default::default(),
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::Block,
            };
        }
        Expr::AnonSub {
            body: stmts,
            is_rw: false,
            is_raw: false,
            is_block: true,
            doc: Default::default(),
        }
    } else {
        let (params, param_defs) = placeholders::placeholder_param_defs(placeholders, &stmts);
        Expr::AnonSubParams {
            params,
            param_defs,
            return_type: None,
            body: stmts,
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::Block,
        }
    }
}

#[cfg(test)]
mod env_only_decl_tests {
    use super::*;

    fn vardecl(name: &str) -> Stmt {
        Stmt::VarDecl {
            marks: Default::default(),
            name: name.to_string(),
            anonymous: false,
            expr: Expr::Literal(crate::ast::Literal::NIL),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        }
    }

    // `my @needed` declared inside a `next unless my @needed = ...` condition
    // parses to `If { cond: !DoStmt(VarDecl @needed) }`. The declaration is in the
    // condition Expr, not the then/else body, so the collector must walk the
    // condition. Regression for the zef `!find-prereq-candidates` `@needed` leak.
    #[test]
    fn collects_my_decl_embedded_in_if_condition() {
        let inner_if = Stmt::If {
            cond: Expr::Unary {
                op: crate::token_kind::TokenKind::Bang,
                expr: Box::new(Expr::DoStmt(Box::new(vardecl("@needed")))),
                word: false,
            },
            then_branch: vec![Stmt::Next(None)],
            else_branch: vec![],
            binding_var: None,
            is_statement_modifier: false,
            is_unless: false,
            with_kind: None,
        };
        // Wrapped in a gather-shaped Block([While { body: [...] }]).
        let body = vec![Stmt::Block(vec![Stmt::While {
            cond: Expr::Literal(crate::ast::Literal::NIL),
            body: vec![inner_if],
            label: None,
            is_statement_modifier: false,
            is_until: false,
            is_bare_term: false,
        }])];
        let mut out = std::collections::HashSet::new();
        collect_all_my_decl_names(&body, &mut out);
        assert!(
            out.contains("@needed"),
            "expected @needed to be collected from the If condition, got {out:?}"
        );
    }

    // Array/hash `my` names in a plain body must be collected (not just scalars).
    #[test]
    fn collects_array_and_hash_decls() {
        let body = vec![vardecl("@arr"), vardecl("%hash"), vardecl("$scalar")];
        let mut out = std::collections::HashSet::new();
        collect_all_my_decl_names(&body, &mut out);
        assert!(out.contains("@arr"));
        assert!(out.contains("%hash"));
        assert!(out.contains("$scalar"));
    }
}

/// The custom routine traits of an anonymous sub (`sub () is foo(1) { }`),
/// together with its declarator documentation (`my $f = #| doc\n sub () { }`),
/// stored behind one optional box. Almost every anonymous sub has neither, and
/// an inline `Vec` made `AnonSubParams` the widest variant, taking every `Expr`
/// from 120 to 128 bytes. The parser and compiler recurse on `Expr` values, so that width
/// is paid in every stack frame; it was enough to overflow the 2 MiB test
/// thread stack in a debug build (`expr_size_guard` pins the size).
#[derive(Debug, Clone, Default, Hash, serde::Serialize, serde::Deserialize)]
pub struct AnonSubTraits(Option<Box<AnonSubExtras>>);

/// The boxed payload of [`AnonSubTraits`].
#[derive(Debug, Clone, Default, Hash, serde::Serialize, serde::Deserialize)]
pub struct AnonSubExtras {
    traits: Vec<AnonSubTrait>,
    doc: crate::decl_doc::DocSlot,
    /// The name of an `anon method NAME`.
    routine_name: Option<Symbol>,
}

/// One custom routine trait: its name and optional argument.
pub type AnonSubTrait = (String, Option<Expr>);

impl AnonSubTraits {
    pub fn as_slice(&self) -> &[AnonSubTrait] {
        self.0.as_deref().map_or(&[], |extras| &extras.traits)
    }

    /// The traits, for a rewriting pass ([`crate::ast_visit::VisitMut`]).
    pub fn as_mut_slice(&mut self) -> &mut [AnonSubTrait] {
        self.0
            .as_deref_mut()
            .map_or(&mut [], |extras| &mut extras.traits)
    }

    /// The name a routine literal carries without installing it
    /// (`anon method m { }`).
    // Cost: O(1).
    pub fn routine_name(&self) -> Option<Symbol> {
        self.0.as_deref().and_then(|extras| extras.routine_name)
    }

    /// Record the name of an `anon method NAME`.
    // Cost: O(1).
    pub fn set_routine_name(&mut self, name: Symbol) {
        self.0.get_or_insert_with(Box::default).routine_name = Some(name);
    }

    /// The declarator documentation the parser attached to this sub.
    pub fn doc(&self) -> Option<&crate::decl_doc::DeclDoc> {
        self.0.as_deref().and_then(|extras| extras.doc.get())
    }

    /// The documentation slot of this sub, which stays empty without one.
    pub fn doc_slot(&self) -> crate::decl_doc::DocSlot {
        self.0
            .as_deref()
            .map(|extras| extras.doc.clone())
            .unwrap_or_default()
    }

    /// Give this sub a documentation slot for the parser to fill.
    pub fn set_doc_slot(&mut self, slot: crate::decl_doc::DocSlot) {
        self.0.get_or_insert_with(Box::default).doc = slot;
    }
}

impl From<Vec<AnonSubTrait>> for AnonSubTraits {
    fn from(v: Vec<AnonSubTrait>) -> Self {
        Self((!v.is_empty()).then(|| {
            Box::new(AnonSubExtras {
                traits: v,
                ..Default::default()
            })
        }))
    }
}

impl std::ops::Deref for AnonSubTraits {
    type Target = [AnonSubTrait];
    fn deref(&self) -> &Self::Target {
        self.as_slice()
    }
}

#[cfg(test)]
mod expr_size_guard {
    #[test]
    fn expr_stays_small() {
        // The parser and compiler recurse on `Expr`, so its width is paid in
        // every frame of that recursion. A 24-byte `Vec` added inline to one
        // variant took it from 120 to 128 bytes and overflowed a debug test
        // thread's stack. Box a new rarely-used payload instead of widening
        // the enum.
        let sz = std::mem::size_of::<super::Expr>();
        assert!(sz <= 120, "size_of::<Expr>() = {sz}, expected <= 120");
    }
}

/// The prefix a user variable trait named like a parser marker (`my $x is __x`)
/// carries in [`Stmt::VarDecl`]'s `custom_traits`.
///
/// The parser files its own markers (`__scalar_bind`, ...)
/// in the same list under a `__` prefix and every consumer filters on it, so a
/// user trait that happens to start with `__` would be dropped as one. A
/// character no identifier holds keeps the two namespaces apart, as
/// `term_names::TERM_PREFIX` does for sigilless names (#14532).
pub const USER_TRAIT_ESCAPE: char = '\u{1}';

/// `name` as it is recorded in `custom_traits`: a user trait that starts with
/// `__` is escaped so it is not taken for a parser marker.
// Cost: O(len) for an escaped name, O(1) otherwise.
pub fn escape_user_trait(name: &str) -> std::borrow::Cow<'_, str> {
    if name.starts_with("__") {
        std::borrow::Cow::Owned(format!("{USER_TRAIT_ESCAPE}{name}"))
    } else {
        std::borrow::Cow::Borrowed(name)
    }
}

/// The source spelling of a recorded user trait: the inverse of
/// [`escape_user_trait`].
// Cost: O(1).
pub fn unescape_user_trait(name: &str) -> &str {
    name.strip_prefix(USER_TRAIT_ESCAPE).unwrap_or(name)
}

/// How a `class` / `role` / `grammar` declaration was written, where the written
/// form is not a trait: the RakuAST layer renders these, nothing dispatches them.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub struct PackageMarks {
    /// `anon class Name`: built but not installed under its name.
    pub anon: bool,
    /// Written with the empty name `::` (`class ::`).
    pub colons: bool,
    /// Written `class ::Name`: the name's leading empty part.
    pub leading_colons: bool,
    /// Written `class Name::`: the name's trailing empty part.
    #[serde(default)]
    pub trailing_colons: bool,
    /// The keyword a registered `EXPORTHOW::DECLARE` declarator (`monitor Name { }`), or
    /// a built-in one whose HOW `EXPORTHOW::SUPERSEDE` replaced, declared the package
    /// with: registration resolves the HOW from it, and the RakuAST layer renders it
    /// as the package's `parsed-declarator`.
    pub declarator: Option<String>,
    /// The name as written when the compiler package-qualified a compound
    /// declaration name (`class M::R` inside a package): the spelling the
    /// declaration also binds in its scope.
    pub source_compound_name: Option<String>,
    /// For each parent the compiler package-qualified, `(qualified, written)`:
    /// when the name is a trait instead (`is foo`) it is dispatched as written
    /// (#11349).
    pub parent_spellings: Vec<(String, String)>,
    /// Number of parent clauses before each custom trait in a class or role header.
    #[serde(default)]
    pub custom_after: Vec<usize>,
    /// The representation a role's `is repr<...>` names, which its puns have.
    #[serde(default)]
    pub role_repr: Option<String>,
}

#[cfg(test)]
mod placeholder_tests {
    use super::*;

    #[test]
    fn a_literal_placeholder_records_its_form() {
        assert_eq!(ParamTarget::of_name(LITERAL_PARAM), ParamTarget::Literal);
        assert!(ParamDef::blank(LITERAL_PARAM.to_string()).is_literal());
        assert!(!ParamDef::blank("x".to_string()).is_literal());
    }

    #[test]
    fn placeholder_names_are_recognised_in_one_place() {
        for name in [
            PARENS_PARAM,
            TYPE_ONLY_PARAM,
            LITERAL_PARAM,
            "__type_capture__T",
        ] {
            assert!(is_param_placeholder_name(name), "{name}");
        }
        for name in ["x", "@", "@xs", "_", ""] {
            assert!(!is_param_placeholder_name(name), "{name}");
        }
        assert!(is_param_placeholder_name(
            &ParamDef::destructure(Vec::new(), false).name
        ));
        assert!(!is_param_placeholder_name(
            &ParamDef::destructure(Vec::new(), true).name
        ));
    }
}
