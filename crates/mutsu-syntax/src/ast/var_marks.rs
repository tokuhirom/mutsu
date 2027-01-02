//! The facts about a `VarDecl` that are neither its traits nor its type: how
//! the parser desugared it, and what the program wrote that the canonical tree
//! drops (ADR-10723 section 6.125). They used to be `__`-prefixed entries of
//! `custom_traits`, which every consumer had to filter back out.

use super::Expr;

/// See the module documentation. `Default` is the plain declaration.
#[derive(Debug, Clone, Default, Hash, serde::Serialize, serde::Deserialize)]
pub struct VarMarks {
    /// The initializer reads the binding the declaration introduces
    /// (`my $x = do { $x }`, `my $*X = $*X + 1`, #9770), found by the scope
    /// pass after parsing or lowering: the read must see a fresh `Any`, not
    /// the outer binding the declaration shadows.
    pub init_sees_self: bool,
    /// An initialized shaped array, `my @a[3] = ...`: its initializer is
    /// `Array.new(shape => ..., data => ...)`, and the value-copy of a plain
    /// `my @u = @shaped` must not strip the shape.
    pub shaped: bool,
    /// A key-typed hash (`my %h{Str}`) whose `Any` value type the parser
    /// supplied; `my Any %h{Str}` writes it, and RakuAST tells them apart.
    pub implicit_value_type: bool,
    /// The hash's `Mix` / `MixHash` type came from an `is Mix` trait, not from
    /// a type written before the name: the RakuAST view renders the trait only.
    /// Not part of [`Self::is_plain`]: it changes no execution path.
    pub type_from_trait: bool,
    /// The type written before the name is the argument of a `QuantHash` trait
    /// now: `my Str %h is SetHash` holds `SetHash[Str]` among its traits and
    /// has no type of its own. The RakuAST view renders the two apart.
    pub type_in_trait: bool,
    /// The type came from an `of` trait written after the name with nothing
    /// before it (`my @a of Int`): the RakuAST view renders a `Trait::Of`, not
    /// the declaration's `type`. Not part of [`Self::is_plain`]: it changes no
    /// execution path.
    pub type_from_of: bool,
    /// In a `.AST` parse, the colonpairs of the declared name as written
    /// (`:foo<g h>` of `my $today:foo<g h>`); the name itself is canonical.
    pub name_colonpairs: Option<Box<str>>,
    /// The argument of `is dynamic(ARG)`, kept for the RakuAST view; the trait
    /// itself is the declaration's `is_dynamic` flag.
    pub dynamic_argument: Option<Box<Expr>>,
    /// Where a written `is dynamic` stands among the declaration's rendered
    /// traits (`my @a is dynamic is default(1)` is 0), kept for the RakuAST
    /// view: the trait itself is the declaration's `is_dynamic` flag. Not part
    /// of [`Self::is_plain`]: it changes no execution path.
    pub dynamic_trait_pos: Option<u16>,
    /// Where the `will` traits (`my @a is default(1) will enter { }`) stand
    /// among the declaration's rendered traits, kept for the RakuAST view: the
    /// parser lifts them into phasers after the declaration. Not part of
    /// [`Self::is_plain`].
    pub will_traits_pos: Option<u16>,
    /// The parameter declaration of a pointy `given` / `with` block
    /// (`given $x -> $v is copy { ... }`) that takes a fresh, writable copy of the topic
    /// with no write-back to the source.
    pub pointy_copy: bool,
    /// The declaration binds the `is raw` parameter of a `given`/`with` block:
    /// the container of the topic, or its bare value.
    pub pointy_raw: bool,
    /// The same declaration for a native-typed parameter, which cannot use `:=`; the
    /// compiler recognizes it as the pointy parameter so `is rw` writes back.
    pub pointy_native_param: bool,
    /// A control block's parameter declaration checks its value as a binding.
    pub pointy_param: bool,
    /// The declaration of a readonly `if`/`with`/`orwith`/`else` pointy
    /// parameter: a plain `$` with no `is rw`, `is raw` or `is copy`
    /// (`if EXPR -> $t { ... }`). It binds no container, so a call argument
    /// naming it is a value that an `is rw` parameter refuses (ADR-19693 D2, #20922).
    pub pointy_readonly: bool,
    /// The parameter of a `while COND -> $v { ... }`, declared in the block the
    /// parser puts around the loop. Not part of [`VarMarks::is_plain`].
    pub loop_param: bool,
    /// One element of a destructured declaration (`my int ($p, $q) = ...`). Rakudo reads
    /// such a native element as the native type, unlike a single `my int $x`. Not part of
    /// [`VarMarks::is_plain`].
    pub signature_element: bool,
    /// The type of a [`Self::signature_element`] is written inside the parentheses
    /// (`my ($p, Int $q)`), where rakudo reads it as a parameter's. Not part of
    /// [`VarMarks::is_plain`].
    pub type_in_signature: bool,
    /// The declaration binds a written parameter to the topic of a `given`, whose block
    /// then has no `$_` of its own: the `given` op leaves the enclosing `$_` in place.
    pub restore_pointy_given_topic: bool,
    /// Built from `my \name = ...` / `my \name := ...`: the declaration is the sigilless term,
    /// which binds its initializer whichever spelling was written.
    pub sigilless_decl: bool,
    /// An expression-position `my Foo $x .= new` whose initializer is the dotty `.=` marker.
    pub method_assign_decl: bool,
    /// A declaration a lifted BEGIN gave a static cell (ADR-0134 slice 2): it is already its
    /// static half and its initializer reads the static value.
    pub begin_static: bool,
    /// The static half of a `:D` scalar, which holds its nominal type object until the
    /// run-time assignment.
    pub begin_static_definite: bool,
    /// The declaration-only half of a binding declaration (`my &f := ...`) that the BEGIN
    /// prologue split off (`begin_prologue::static_bind_decl`): the whole binding declaration
    /// stays in the run-time remainder and binds the name there. Until it does, the name is
    /// declared but not bound, so a closure compiled in the remainder before it must not
    /// capture the name (#16351).
    pub static_bind_half: bool,
    /// The static half split off a declaration with an initializer
    /// (`runtime::phasers::split_var_decl`: `my $o;` of `my $o = 42`), whose
    /// assignment runs at the declaration's position. It only creates the
    /// container, so it runs no user code (#20001). Not part of
    /// [`VarMarks::is_plain`]: the half compiles as the plain declaration it is.
    pub static_half: bool,
    /// A `:=` declaration that aliases the container its initializer names
    /// (`my @a := @b`, `my $x := $y`, a pointy parameter): the compiler binds
    /// instead of storing a copy, so the bound container keeps its type (a
    /// List stays a List). Not part of [`VarMarks::is_plain`]: the declaration
    /// sat in a bind group before the mark existed and every "plain `my`"
    /// test still saw it as plain.
    pub bound: bool,
    /// The declared name is a sigilless term, which the compiler tracks as such
    /// (see [`TermMark`]).
    pub term: TermMark,
    /// The `my $.x` declaration (a `Stmt::HasDecl`) this lexical was expanded
    /// from, inside a routine or block of a package body: the declaration
    /// generates an accessor method returning this variable
    /// (`rakuast::lexical_accessor`). The RakuAST view renders the original
    /// declaration instead of the expansion. Not part of
    /// [`VarMarks::is_plain`]: the lexical compiles as the plain declaration
    /// it is.
    pub accessor_of: Option<Box<super::Stmt>>,
    /// The declaration's user variable traits were lifted off it
    /// (`var_trait_lift::strip_user_traits`): a role one of them mixed into
    /// an `@`/`%` sees the initializer's store as the container's
    /// initialization, `STORE(..., :INITIALIZE)`, as in Rakudo (#21609). Not
    /// part of [`VarMarks::is_plain`]: the declaration compiles as the plain
    /// one it is.
    pub user_traits_lifted: bool,
    /// The declaration is the import of a `use` in a type's or package's body
    /// (`rakuast::body_imports`): it binds the variable the named module
    /// exports under the declared name, and the initializer is there for the
    /// shape of the bind only. Not part of [`VarMarks::is_plain`].
    pub imported_from: Option<Box<str>>,
    /// The module's `sub EXPORT` returned the variable of `imported_from`, and
    /// the import set of the `use` holds it. Not part of
    /// [`VarMarks::is_plain`].
    pub imported_by_hook: bool,
    /// Where a single variable's `my`/`our`/`state` declaration was written,
    /// for the worry about declaring it again. Not part of
    /// [`VarMarks::is_plain`]: it changes no execution path.
    pub declared_at: DeclSite,
    /// What the scope already had under the name, found by the scope pass: the
    /// declaration then names that variable (#24918). Not part of
    /// [`VarMarks::is_plain`].
    pub redeclares: Redeclares,
    /// Set by the compiler on a `state` variable of an `ENTER` or a `NEXT`
    /// phaser's own block. Not part of [`VarMarks::is_plain`].
    pub state_site: Option<StateSite>,
    /// Set by the compiler on a `constant` that is compiled as the `my` of its
    /// scope and stored in its package besides. Not part of
    /// [`VarMarks::is_plain`].
    pub in_package_too: bool,
}

/// A `state` variable that a run of its block does not start afresh. The copies
/// the compiler makes of one phaser body share it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub struct StateSite {
    /// Tells the variable from the others of the same code object.
    pub id: u32,
    /// Whether each run of the loop starts it afresh. Nothing does otherwise.
    pub per_loop: bool,
    /// Whether a statement modifier guards the declaration, whose variable the
    /// statements after it name too.
    pub guarded: bool,
    /// Where the phaser's block starts in its source, which tells the variable
    /// from those of another routine of the same name.
    pub at: u32,
}

/// What a `my` declares again in its own scope.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
pub enum Redeclares {
    /// Nothing: the declaration makes a variable.
    #[default]
    No,
    /// A parameter, or a variable the scope has without a declaration.
    Parameter,
    /// A variable that another declaration made.
    Variable,
}

/// The place in the source a declared name ends at. It takes no part in a
/// declaration's identity, as [`super::SrcSpan`] does not.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct DeclSite {
    /// The offset in the unit's source, `u32::MAX` for none.
    pub at: u32,
    /// Whether the compiler's worries are on there (`no worries`).
    pub worries: bool,
}

impl DeclSite {
    /// Whether a place was recorded.
    // Cost: O(1).
    pub fn is_some(self) -> bool {
        self.at != u32::MAX
    }
}

impl Default for DeclSite {
    fn default() -> Self {
        DeclSite {
            at: u32::MAX,
            worries: false,
        }
    }
}

impl std::hash::Hash for DeclSite {
    fn hash<H: std::hash::Hasher>(&self, _state: &mut H) {}
}

/// How a declaration introduces a sigilless term (`my \x = 5`, `my \x := $y`,
/// a pointy `-> \x`): the name reads from its local slot, not through `env`
/// as a `$`-scalar or a bare package lookup.
#[derive(
    Debug, Clone, Copy, Default, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize,
)]
pub enum TermMark {
    /// An ordinary declaration.
    #[default]
    No,
    /// A term whose readonly state something else settles; the declaration only
    /// stores it under its term key.
    Slot,
    /// A term that is readonly once declared: the value itself is bound, and a
    /// later write is refused.
    Readonly,
    /// A term bound to whatever its initializer denotes (`my \x := $y`):
    /// whether it is writable depends on that value, which only the run time
    /// knows (`OpCode::MarkSigillessBind`).
    Bound,
}

impl VarMarks {
    /// The type the source wrote before the name: `type_constraint`, unless it
    /// is the one an `is Mix` or `is Hash[Int]` trait implied.
    // Cost: O(1).
    pub fn written_type<'a>(&self, type_constraint: &'a Option<String>) -> Option<&'a str> {
        type_constraint.as_deref().filter(|_| !self.type_from_trait)
    }

    /// Give a declaration without a type the one its `is Array[V]`, `is
    /// Hash[V]` or `is Hash[V,K]` trait implies: `my %h is Hash[Int,Str]`
    /// checks its elements as `my Int %h{Str}` does.
    // Cost: O(n) per trait, n = length of the trait's name.
    pub fn imply_element_type(
        &mut self,
        sigil: char,
        traits: &[(String, Option<super::Expr>)],
        type_constraint: &mut Option<String>,
        keyed: bool,
    ) {
        // `my %h{Int} is Hash[Int]` holds `Any` under `Int` keys.
        if type_constraint.is_some() || keyed {
            return;
        }
        let containers: &[&str] = match sigil {
            '@' => &["Array[", "array["],
            '%' => &["Hash["],
            _ => return,
        };
        let Some(arguments) = traits.iter().find_map(|(name, _)| {
            containers
                .iter()
                .find_map(|container| name.strip_prefix(container)?.strip_suffix(']'))
        }) else {
            return;
        };
        *type_constraint = match (&crate::parser::split_top_level_commas(arguments)[..], sigil) {
            ([value], _) => Some(value.trim().to_string()),
            // A third argument is the default, no part of the type.
            ([value, key, ..], '%') => {
                Some(super::keyed_hash::join(Some(value.trim()), key.trim()))
            }
            // An `Array` takes one parameter: the run time refuses it.
            _ => return,
        };
        self.type_from_trait = true;
    }

    /// Give the `QuantHash` trait of a typed `@` or `%` declaration the
    /// type written before the name: `my Str %h is SetHash` is a
    /// `SetHash[Str]`, whose elements are checked, not its values. False when
    /// the declaration has a key type too, which no `QuantHash` takes.
    // Cost: O(t + n), t = traits, n = length of the type.
    pub fn type_quant_hash(
        &mut self,
        sigil: char,
        traits: &mut [(String, Option<super::Expr>)],
        type_constraint: &mut Option<String>,
    ) -> bool {
        if !matches!(sigil, '@' | '%') || self.type_from_trait {
            return true;
        }
        let Some((name, _)) = traits.iter_mut().find(|(name, arg)| {
            arg.is_none()
                && matches!(
                    name.split('[').next().unwrap_or(name),
                    "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash"
                )
        }) else {
            return true;
        };
        let Some(written) = type_constraint.take() else {
            return true;
        };
        if super::keyed_hash::split(&written).is_some() {
            return false;
        }
        // The run time reads a `Mix` variable's container off its type.
        if sigil == '%' && name.starts_with("Mix") {
            *type_constraint = Some(name.clone());
        }
        *name = format!("{name}[{written}]");
        self.type_in_trait = true;
        true
    }

    /// True for a declaration the parser built without any of these marks,
    /// which every "plain `my` declaration" test needs (a guard spelled
    /// `custom_traits.is_empty()` once excluded the marked ones by accident).
    // Cost: O(1).
    pub fn is_plain(&self) -> bool {
        !self.init_sees_self
            && !self.shaped
            && !self.implicit_value_type
            && self.name_colonpairs.is_none()
            && self.dynamic_argument.is_none()
            && !self.pointy_copy
            && !self.pointy_native_param
            && !self.pointy_param
            && !self.pointy_readonly
            && !self.restore_pointy_given_topic
            && !self.sigilless_decl
            && !self.method_assign_decl
            && !self.begin_static
            && !self.begin_static_definite
            && !self.static_bind_half
            && self.term == TermMark::No
    }
}

/// `decl` with its [`VarMarks::bound`] mark set; anything but a `VarDecl` is
/// returned as is.
// Cost: O(1).
pub fn with_bound_mark(mut decl: super::Stmt) -> super::Stmt {
    if let super::Stmt::VarDecl { marks, .. } = &mut decl {
        marks.bound = true;
    }
    decl
}

/// `decl` with its [`VarMarks::term`] mark set; anything but a `VarDecl` is
/// returned as is.
// Cost: O(1).
pub fn with_term_mark(mut decl: super::Stmt, term: TermMark) -> super::Stmt {
    if let super::Stmt::VarDecl { marks, .. } = &mut decl {
        marks.term = term;
    }
    decl
}

/// `binding`, a pointy `given`/`with` parameter's binding, with its
/// declaration marked [`VarMarks::restore_pointy_given_topic`]: the `given`
/// leaves the enclosing `$_` in place (`given 5 -> $x { $_ }` sees and assigns
/// the outer topic). A binding that is not a statement sequence is wrapped in
/// one, so the mark is always on a member of a sequence that
/// [`restores_pointy_given_topic`] reads.
// Cost: O(n), n = statements of the binding.
pub fn with_restore_pointy_given_topic(mut binding: super::Stmt) -> super::Stmt {
    if binding.sequence_mut().is_none() {
        binding = super::Stmt::SyntheticBlock(vec![binding]);
    }
    if let Some(super::Stmt::VarDecl { marks, .. }) = binding
        .sequence_mut()
        .into_iter()
        .flatten()
        .rev()
        .find(|stmt| matches!(stmt, super::Stmt::VarDecl { .. }))
    {
        marks.restore_pointy_given_topic = true;
    }
    binding
}

/// Whether `stmt` is a binding built by [`with_restore_pointy_given_topic`].
// Cost: O(n), n = statements of the sequence.
pub fn restores_pointy_given_topic(stmt: &super::Stmt) -> bool {
    match stmt {
        super::sequence!(stmts) => stmts.iter().any(|stmt| {
            matches!(stmt, super::Stmt::VarDecl { marks, .. } if marks.restore_pointy_given_topic)
        }),
        _ => false,
    }
}

/// Whether `expr` is the value of the topic that a pointy block's parameter
/// takes, as the parser writes it.
// Cost: O(1).
pub fn is_pointy_topic_value(expr: &super::Expr) -> bool {
    match expr {
        super::Expr::GivenPointyTopic => true,
        super::Expr::Itemize(inner) => matches!(**inner, super::Expr::GivenPointyTopic),
        _ => false,
    }
}

/// Whether `stmt` binds the plain `$_` of `given EXPR -> $_ { ... }`, the
/// block's own topic, to the topic's value.
// Cost: O(1).
pub fn binds_plain_pointy_topic(stmt: &super::Stmt) -> bool {
    matches!(stmt, super::Stmt::Assign { name, expr, op: super::AssignOp::Bind, .. }
        if name == "_" && is_pointy_topic_value(expr))
}

/// Whether `expr` is the hidden lexical that holds the container of the block's
/// `$_` in `given EXPR -> $_ is copy { ... }` (`pointy_topic_bind`).
// Cost: O(1).
pub fn is_hidden_topic_parameter(expr: &super::Expr) -> bool {
    matches!(expr, super::Expr::Var(name)
        if name == crate::rakuast::pointy_bind::GIVEN_POINTY_TOPIC)
}

/// The statement that declares the parameter of a pointy `given`/`with` body
/// whose head statement is `stmt`: that of the hidden lexical where the
/// parameter is a `$_` with a container of its own, else `stmt`.
// Cost: O(1).
pub fn pointy_parameter(stmt: &super::Stmt) -> &super::Stmt {
    match stmt {
        super::Stmt::SyntheticBlock(stmts) => match stmts.as_slice() {
            [parameter, super::Stmt::Assign { expr, .. }] if is_hidden_topic_parameter(expr) => {
                parameter
            }
            _ => stmt,
        },
        _ => stmt,
    }
}

/// Whether `stmt` binds the parameter of a pointy `given`/`with` body to the
/// topic, which the parser puts ahead of the body's own statements.
// Cost: O(n), n = statements of the sequence.
pub fn binds_pointy_topic(stmt: &super::Stmt) -> bool {
    match pointy_parameter(stmt) {
        super::sequence!(stmts) => stmts.iter().any(|stmt| match stmt {
            super::Stmt::VarDecl { expr, .. } => is_pointy_topic_value(expr),
            _ => false,
        }),
        stmt => binds_plain_pointy_topic(stmt),
    }
}

/// The bind group of `stmts` ([`super::Stmt::BindGroup`]), which holds a
/// declaration marked [`VarMarks::bound`] (built with [`with_bound_mark`]) and
/// the statements that go with it. The one producer of the variant.
// Cost: O(1).
pub fn bind_group(stmts: Vec<super::Stmt>) -> super::Stmt {
    debug_assert!(
        stmts
            .iter()
            .any(|s| matches!(s, super::Stmt::VarDecl { marks, .. } if marks.bound)),
        "a bind group holds a bound declaration"
    );
    super::Stmt::BindGroup(stmts)
}

/// The bind group holding just `decl`, marked bound.
// Cost: O(1).
pub fn bound_decl_group(decl: super::Stmt) -> super::Stmt {
    bind_group(vec![with_bound_mark(decl)])
}
