//! The lexical-scope questions `OUTER::` / `OUTERS::` ask, in one place.
//!
//! `OUTER::` is a *lexical* construct, so which binding it names is settled by
//! the shape of the source, not by anything the VM can observe while running:
//! the compiler owns the answer (see `Compiler::emit_outer_var_access`). That
//! works only as long as the pseudo-package is spelled literally. The indirect
//! form `$::($name)::x` computes the very same lookup from a string that does
//! not exist until run time, so the *decision* must be reachable from the VM
//! while the *inputs* to it stay compile-time.
//!
//! This module is the seam: [`resolve_outer`] / [`resolve_outers`] take the
//! scope chain as plain data, so the compiler calls them with its live fields
//! and the VM calls them through a [`LexScopeChain`] baked into the code chunk
//! at the emit point. Both hand over the same chain (`Compiler::full_scope_chain`),
//! so one implementation answers both spellings and they cannot drift.

use std::borrow::Borrow;
use std::collections::HashMap;
use std::ops::{Deref, DerefMut};

/// One compiled scope's declarations: name -> the slot recorded for it (`None`
/// unless a shadow-slot build recorded one). Mirrors `Compiler::local_scopes`.
///
/// A frame dereferences to that name -> slot map, and also remembers the
/// declared type of each plain scalar the scope declares
/// ([`ScopeFrame::record_scalar_type`]). Keeping the type in the frame, rather
/// than in a table parallel to the chain, is what keeps it in step with the
/// scope: the frame is popped, parked (`pending_scope_frame`) and handed to a
/// nested compiler as one value, so a type can never outlive, or be attributed
/// to, a scope it was not declared in.
#[derive(Debug, Clone, Default)]
pub struct ScopeFrame {
    slots: HashMap<String, Option<u32>>,
    /// The declared type of each plain `my`/`state`/`our` scalar this scope
    /// declares (`None` when it is untyped). Compile-time only: it is not part
    /// of a baked [`LexScopeChain`]'s encoding.
    scalar_types: HashMap<String, Option<String>>,
    /// Every variable this scope's statement list declares, noted at scope
    /// entry, before any of them is compiled: a static pad holds a lexical
    /// from the scope's start (`EVAL` before `my $y` names it, #10511).
    /// Compile-time only, like `scalar_types`.
    predeclared: std::collections::HashSet<String>,
    /// The written types of those of `predeclared` that have one: a pad holds
    /// a variable's default from the scope's start. Compile-time only, like
    /// `scalar_types`.
    predeclared_types: HashMap<String, String>,
    /// Those of `predeclared` that are `our` declarations. Compile-time only,
    /// like `scalar_types`.
    our_names: std::collections::HashSet<String>,
    /// Those of `predeclared` that are constants, `our` or `my`. Compile-time
    /// only, like `scalar_types`.
    constants: std::collections::HashSet<String>,
    /// Sigilless declarations later in this scope's source. A closure compiled
    /// before one must retain the type that was visible at its definition.
    future_sigilless: std::collections::HashSet<String>,
    /// The types this scope declares (`class`/`role`, `our` or `my`), by the
    /// spelling the program writes, to the name the registry holds them
    /// under (a `my` type's storage name `Name\0<decl-id>`). An `OUTER::`
    /// lookup of a type resolves through it at compile time (#18213).
    /// Compile-time only, like `scalar_types`.
    types: HashMap<String, String>,
    /// The types this scope's statement list declares, noted at scope entry:
    /// a hoisted routine's signature names one before its declaration is
    /// compiled (#23111). As `types`, but `None` for a type whose registered
    /// name the compiler does not know (a subset, an enum, a package's own).
    /// Compile-time only, like `scalar_types`.
    types_ahead: HashMap<String, Option<String>>,
    /// The keys of the enums this scope's statement list declares, each with
    /// its full spelling (`a` of `enum E <a b>` is `E::a`). Compile-time only,
    /// like `scalar_types`.
    enum_keys: HashMap<String, String>,
    /// Those of `enum_keys` whose declaration is compiled: a word written
    /// before it means what the scopes around this one declare.
    enum_keys_reached: std::collections::HashSet<String>,
    /// The `my package`s (`my module`s) this scope's statement list declares,
    /// by spelling, with the names they are stored under. Compile-time only,
    /// like `scalar_types`.
    lexical_packages: HashMap<String, String>,
    /// The other packages this scope's statement list declares, by spelling,
    /// with their full names. Compile-time only, like `scalar_types`.
    open_packages: HashMap<String, String>,
    /// Qualified terms installed by packages declared in this scope.
    /// Compile-time only, like `open_packages`.
    package_constants: std::collections::HashSet<crate::symbol::Symbol>,
    /// The plain scalars this scope binds with no container of their own: a
    /// `my $x := <value>` or a `my $x := <readonly alias>` that nothing
    /// rebinds (ADR-19693 D2). A call argument naming one is a value.
    /// Compile-time only, like `scalar_types`.
    readonly_scalars: std::collections::HashSet<String>,
    /// The plain scalars this scope declares with `my` and a container of
    /// their own that nothing rebinds: never read-only. Compile-time only,
    /// like `scalar_types`.
    writable_scalars: std::collections::HashSet<String>,
    /// How many ops the chunk had when this scope was opened (`None` before
    /// that). Compile-time only, like `scalar_types`.
    pub first_op: Option<u32>,
    /// Whether no block of the source opens this scope: the parameter of
    /// `if C -> $x { }`, or a wrapper the compiler makes. What it declares
    /// belongs to the block inside it, and `OUTER::` does not count it
    /// (#23597). Compile-time only, like `scalar_types`.
    pub no_block: bool,
    /// The class or role whose body this scope is, as `name#decl-id`. Every
    /// body of a scope has the same place in the scope chain, and the
    /// variables of one outlive it, so the keys `OUTER::` finds their cells by
    /// name the body too. Compile-time only, like `scalar_types`.
    pub type_body: Option<String>,
    /// What the class or role body of `type_body` declares besides its
    /// variables. Compile-time only, like `scalar_types`.
    pub body_terms: Vec<BodyTerm>,
    /// The routines this scope declares, as far as they are noted: each hides
    /// a code variable of the name further out. Compile-time only, like
    /// `scalar_types`.
    routines: std::collections::HashSet<crate::symbol::Symbol>,
}

/// A constant, an enum, an enum's key, a subset or a `my` rule (`&r`) of a
/// class or role body.
#[derive(Debug, Clone, Default)]
pub struct BodyTerm {
    pub name: String,
    /// The full spelling (`E::a`) of an enum's key.
    pub enum_key: Option<String>,
}

impl ScopeFrame {
    /// Note that this scope declares the routine `name`.
    // Cost: O(1) expected.
    pub fn note_routine(&mut self, name: crate::symbol::Symbol) {
        self.routines.insert(name);
    }

    /// Whether this scope is noted to declare the routine `name`.
    // Cost: O(1) expected.
    pub fn declares_routine(&self, name: crate::symbol::Symbol) -> bool {
        self.routines.contains(&name)
    }

    /// Whether the class or role body declares `name` as one of its terms.
    // Cost: O(t), t = the body's terms.
    pub fn declares_body_term(&self, name: &str) -> bool {
        self.body_terms.iter().any(|term| term.name == name)
    }

    /// Record that this scope declares the type spelled `name`, registered
    /// as `registered`. A spelling's first declaration in the scope wins: a
    /// stub (`my class C { ... }`) and its completion share the stub's
    /// registration.
    // Cost: O(|name| + |registered|).
    pub fn record_type(&mut self, name: &str, registered: String) {
        self.types.entry(name.to_string()).or_insert(registered);
    }

    /// Note at scope entry that this scope declares the type spelled `name`,
    /// registered as `registered` if that is known.
    // Cost: O(|name| + |registered|).
    pub fn note_type_ahead(&mut self, name: &str, registered: Option<String>) {
        self.types_ahead
            .entry(name.to_string())
            .or_insert(registered);
    }

    /// Note at scope entry that this scope declares the enum key `key`, whose
    /// full spelling is `full`. A key of two enums of the scope means neither
    /// (`X::PoisonedAlias`): its full spelling is the key itself.
    // Cost: O(|key| + |full|).
    pub fn note_enum_key(&mut self, key: &str, full: String) {
        let known = self
            .enum_keys
            .entry(key.to_string())
            .or_insert_with(|| full.clone());
        if *known != full {
            *known = key.to_string();
        }
    }

    /// The full spelling of the enum key this scope declares as `key`.
    // Cost: O(|key|).
    pub fn enum_key(&self, key: &str) -> Option<&str> {
        self.enum_keys.get(key).map(String::as_str)
    }

    /// Note that the declaration of the enum key `key` is compiled.
    // Cost: O(|key|).
    pub fn reach_enum_key(&mut self, key: &str) {
        self.enum_keys_reached.insert(key.to_string());
    }

    /// Whether this scope declares the enum key `key` further on.
    // Cost: O(|key|).
    pub fn enum_key_ahead(&self, key: &str) -> bool {
        self.enum_keys.contains_key(key) && !self.enum_keys_reached.contains(key)
    }

    /// The enum keys this scope declares.
    // Cost: O(1), then O(1) a key.
    pub fn enum_key_names(&self) -> impl Iterator<Item = &str> {
        self.enum_keys.keys().map(String::as_str)
    }

    // Cost: O(1) expected.
    pub fn note_package_constant(&mut self, name: crate::symbol::Symbol) {
        self.package_constants.insert(name);
    }

    // Cost: O(1) expected.
    pub fn names_package_constant(&self, name: crate::symbol::Symbol) -> bool {
        self.package_constants.contains(&name)
    }

    /// Note at scope entry that this scope declares the lexical package `name`,
    /// stored as `storage`.
    // Cost: O(|name| + |storage|).
    pub fn note_lexical_package(&mut self, name: &str, storage: String) {
        self.lexical_packages
            .entry(name.to_string())
            .or_insert(storage);
    }

    /// The name the lexical package this scope declares as `name` is stored
    /// under.
    // Cost: O(|name|).
    pub fn lexical_package(&self, name: &str) -> Option<&str> {
        self.lexical_packages.get(name).map(String::as_str)
    }

    /// Note at scope entry that this scope declares the package `name`, no
    /// lexical one, whose full name is `full`.
    // Cost: O(|name| + |full|).
    pub fn note_open_package(&mut self, name: &str, full: String) {
        self.open_packages.entry(name.to_string()).or_insert(full);
    }

    /// The full name of the package, lexical or not, that this scope declares
    /// as `name`.
    // Cost: O(|name|).
    pub fn package_named(&self, name: &str) -> Option<&str> {
        self.lexical_package(name)
            .or_else(|| self.open_packages.get(name).map(String::as_str))
    }

    /// The types and packages this scope declares, by spelling.
    // Cost: O(1), the iteration O(n), n = the types and packages.
    pub fn package_names(&self) -> impl Iterator<Item = &str> {
        self.lexical_packages
            .keys()
            .chain(self.open_packages.keys())
            .chain(self.types.keys())
            .chain(self.types_ahead.keys())
            .map(String::as_str)
    }

    /// What this scope declares under the type spelling `name`, before or
    /// after the point being compiled: `None` for nothing, `Some(None)` for
    /// something whose registered name is not known.
    // Cost: O(|name|).
    pub fn type_in_scope(&self, name: &str) -> Option<Option<&str>> {
        match self.types_ahead.get(name) {
            Some(registered) => Some(registered.as_deref()),
            None if self.contains_key(name) || self.predeclared.contains(name) => Some(None),
            None => self.declared_type(name).map(Some),
        }
    }

    /// Whether this scope declares a type spelled `name`, before or after the
    /// point being compiled.
    // Cost: O(|name|).
    pub fn names_type(&self, name: &str) -> bool {
        self.types_ahead.contains_key(name) || self.types.contains_key(name)
    }

    /// The registry name of the type this scope declares as `name`.
    // Cost: O(|name|).
    pub fn declared_type(&self, name: &str) -> Option<&str> {
        self.types.get(name).map(String::as_str)
    }

    pub fn new() -> Self {
        Self::default()
    }

    /// Record that this scope declares the plain scalar `name` with the declared
    /// type `ty` (`None` for an untyped one).
    // Cost: O(|name| + |ty|).
    pub fn record_scalar_type(&mut self, name: &str, ty: Option<&str>) {
        self.scalar_types
            .insert(name.to_string(), ty.map(str::to_string));
    }

    /// The declared type recorded for the scalar `name`: `None` when this scope
    /// recorded nothing for it, `Some(None)` for an untyped declaration.
    // Cost: O(|name|).
    pub fn scalar_type(&self, name: &str) -> Option<Option<&str>> {
        self.scalar_types.get(name).map(Option::as_deref)
    }

    /// Record whether this scope's declaration of the plain scalar `name` is
    /// bound with no container of its own (see `readonly_scalars`). A later
    /// declaration of the same name in the same scope replaces the verdict.
    // Cost: O(|name|).
    pub fn record_readonly_scalar(&mut self, name: &str, readonly: bool) {
        if readonly {
            self.readonly_scalars.insert(name.to_string());
        } else {
            self.readonly_scalars.remove(name);
        }
    }

    /// Whether this scope's declaration of `name` has no container of its own.
    // Cost: O(|name|).
    pub fn readonly_scalar(&self, name: &str) -> bool {
        self.readonly_scalars.contains(name)
    }

    /// Record whether this scope's declaration of the plain scalar `name` keeps
    /// a writable container for good (see `writable_scalars`). A later
    /// declaration of the same name in the same scope replaces the verdict.
    // Cost: O(|name|).
    pub fn record_writable_scalar(&mut self, name: &str, writable: bool) {
        if writable {
            self.writable_scalars.insert(name.to_string());
        } else {
            self.writable_scalars.remove(name);
        }
    }

    /// Whether this scope's declaration of `name` is writable for good.
    // Cost: O(|name|).
    pub fn writable_scalar(&self, name: &str) -> bool {
        self.writable_scalars.contains(name)
    }

    /// Note that this scope's statement list declares `name` somewhere, with
    /// `our` when `is_our`.
    // Cost: O(|name|).
    pub fn note_predeclared(&mut self, name: &str, is_our: bool) {
        self.predeclared.insert(name.to_string());
        if is_our {
            self.our_names.insert(name.to_string());
        }
    }

    /// Note the type `ty` that the declaration of `name`, one of this scope's
    /// statement list, is written with.
    // Cost: O(|name| + |ty|).
    pub fn note_predeclared_type(&mut self, name: &str, ty: &str) {
        self.predeclared_types
            .insert(name.to_string(), ty.to_string());
    }

    /// The type [`Self::note_predeclared_type`] noted for `name`.
    // Cost: O(|name|).
    pub fn predeclared_type(&self, name: &str) -> Option<&str> {
        self.predeclared_types.get(name).map(String::as_str)
    }

    /// The variables this scope's statement list declares after the point
    /// being compiled, each with the type it is written with.
    // Cost: O(1) to build the iterator, a hash probe per name.
    pub fn declared_later(&self) -> impl Iterator<Item = (&str, Option<&str>)> {
        self.predeclared
            .iter()
            .filter(|name| !self.slots.contains_key(*name))
            .map(|name| {
                let ty = self.predeclared_types.get(name).map(String::as_str);
                (name.as_str(), ty)
            })
    }

    /// Note that `name`, which this scope's statement list declares, is a
    /// constant.
    // Cost: O(|name|).
    pub fn note_constant(&mut self, name: &str) {
        self.constants.insert(name.to_string());
    }

    /// Whether this scope's statement list declares the constant `name`.
    // Cost: O(|name|).
    pub fn declares_constant(&self, name: &str) -> bool {
        self.constants.contains(name)
    }

    /// Whether this scope's statement list declares `name` with `our`.
    // Cost: O(|name|).
    pub fn declares_our(&self, name: &str) -> bool {
        self.our_names.contains(name)
    }

    // Cost: O(|name|).
    pub fn note_future_sigilless(&mut self, name: &str) {
        self.future_sigilless.insert(name.to_string());
    }

    /// The sigilless variables this scope's statement list declares.
    // Cost: O(1).
    pub fn future_sigilless(&self) -> impl Iterator<Item = &str> {
        self.future_sigilless.iter().map(String::as_str)
    }

    /// Whether this scope declares the sigilless variable `name` somewhere.
    // Cost: O(|name|).
    pub fn has_future_sigilless(&self, name: &str) -> bool {
        self.future_sigilless.contains(name)
    }

    /// The names this scope declares: those compiled so far and those its
    /// statement list declares later.
    // Cost: O(1) to build the iterator.
    pub fn all_declared_names(&self) -> impl Iterator<Item = &String> {
        self.slots.keys().chain(self.predeclared.iter())
    }

    /// Whether this scope declares `name`: compiled so far, or declared later
    /// in its statement list ([`Self::all_declared_names`]).
    // Cost: O(1), two hash probes.
    pub fn declares(&self, name: &str) -> bool {
        self.slots.contains_key(name) || self.predeclared.contains(name)
    }
}

impl Deref for ScopeFrame {
    type Target = HashMap<String, Option<u32>>;
    fn deref(&self) -> &Self::Target {
        &self.slots
    }
}

impl DerefMut for ScopeFrame {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.slots
    }
}

impl FromIterator<(String, Option<u32>)> for ScopeFrame {
    fn from_iter<I: IntoIterator<Item = (String, Option<u32>)>>(iter: I) -> Self {
        Self {
            slots: iter.into_iter().collect(),
            scalar_types: HashMap::new(),
            our_names: Default::default(),
            constants: Default::default(),
            predeclared: std::collections::HashSet::new(),
            predeclared_types: HashMap::new(),
            future_sigilless: std::collections::HashSet::new(),
            types_ahead: HashMap::new(),
            enum_keys: HashMap::new(),
            enum_keys_reached: Default::default(),
            lexical_packages: HashMap::new(),
            open_packages: HashMap::new(),
            package_constants: Default::default(),
            types: HashMap::new(),
            readonly_scalars: std::collections::HashSet::new(),
            writable_scalars: std::collections::HashSet::new(),
            first_op: None,
            no_block: false,
            type_body: None,
            body_terms: Vec::new(),
            routines: Default::default(),
        }
    }
}

impl<'a> IntoIterator for &'a ScopeFrame {
    type Item = (&'a String, &'a Option<u32>);
    type IntoIter = std::collections::hash_map::Iter<'a, String, Option<u32>>;
    fn into_iter(self) -> Self::IntoIter {
        self.slots.iter()
    }
}

impl IntoIterator for ScopeFrame {
    type Item = (String, Option<u32>);
    type IntoIter = std::collections::hash_map::IntoIter<String, Option<u32>>;
    fn into_iter(self) -> Self::IntoIter {
        self.slots.into_iter()
    }
}

/// What an `OUTER::` / `OUTERS::` lookup of one name resolves to.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OuterResolution {
    /// The named scope does not declare the name, so the lookup is Nil.
    /// `OUTER` names exactly ONE scope (packages.rakudoc: "Symbols in the next
    /// outer lexical scope"), so it must NOT fall back to whatever an enclosing
    /// scope happens to bind under the same name -- that cascade is `OUTERS`.
    NotDeclared,
    /// Read the name from `depth` scopes out. `slot` is the emit-point slot of
    /// the binding visible there; only shadow-slot builds consult it.
    Read { depth: usize, slot: Option<u32> },
}

/// The slot of the binding `bare` has `depth` scopes out, as seen from the
/// emit point: start at the currently-visible slot and undo each intervening
/// scope's shadowing record, innermost first.
fn resolve_slot(
    scopes: &[impl Borrow<ScopeFrame>],
    local_map: &HashMap<String, u32>,
    name: &str,
    depth: usize,
) -> Option<u32> {
    let n = scopes.len();
    if depth >= n {
        return None;
    }
    let target = n - 1 - depth;
    let mut slot = local_map.get(name).copied();
    for frame in scopes[target + 1..].iter().rev().map(Borrow::borrow) {
        if let Some(prev) = frame.get(name) {
            slot = *prev;
        }
    }
    slot
}

/// Resolve `OUTER::` at `depth` (`$OUTER::x` is depth 1, `$OUTER::OUTER::x` is 2).
///
/// Whenever the target scope is inside this compilation frame the answer is
/// settled outright -- `scopes` records which names each scope declares, so
/// "declared there?" needs no runtime guessing. Only a `depth` that crosses the
/// outermost frame is unknowable here (the enclosing frame is a separate
/// compilation), and is left to the runtime's captured-env walk in
/// `Interpreter::get_outer_var`.
pub fn resolve_outer(
    scopes: &[impl Borrow<ScopeFrame>],
    local_map: &HashMap<String, u32>,
    bare: &str,
    depth: usize,
) -> OuterResolution {
    let n = scopes.len();
    // The topic is exempt: EVERY block and routine scope declares its own `$_`
    // (a block's implicitly as `$_ is raw = OUTER::<$_>`, a routine's as a fresh
    // undefined one), so "does the target scope declare it?" is always yes and
    // the question is only ever what that `$_` holds -- which the runtime path
    // answers. `_` is never in `scopes` because it is never spelled as a
    // declaration, so without this it would resolve to a constant Nil.
    let implicitly_declared = bare == "_";
    if depth < n && !implicitly_declared && !scopes[n - 1 - depth].borrow().contains_key(bare) {
        return OuterResolution::NotDeclared;
    }
    OuterResolution::Read {
        depth,
        slot: resolve_slot(scopes, local_map, bare, depth),
    }
}

/// Whether `OUTER::` at `depth` names the very binding an unqualified lookup of
/// `bare` sees from the emit point -- i.e. no scope between the current one
/// (inclusive) and the target scope (exclusive) shadows it.
///
/// A WRITE through `$OUTER::x` (`$OUTER::x := $y`, `$OUTER::x = 5`) is then
/// exactly a write to the plain `$x`, so the compiler can route it through the
/// ordinary assignment / rebind machinery, which already keeps the declaring
/// slot, a captured cell and the env overlay coherent (ADR-0097 §15).
///
/// The target scope must declare `bare` when it lies inside the chain. A
/// `depth` that crosses the chain's outermost scope is answered the way the
/// read side ([`resolve_outer`]) answers it -- by the runtime's outward
/// cascade -- so it qualifies whenever no in-chain scope shadows the name.
/// The topic `$_` never qualifies: every block declares its own.
// Cost: O(d), d = the number of scopes between the emit point and the target.
pub fn outer_is_visible_binding(
    scopes: &[impl Borrow<ScopeFrame>],
    bare: &str,
    depth: usize,
) -> bool {
    if depth == 0 || bare == "_" {
        return false;
    }
    let n = scopes.len();
    let inner = if depth < n {
        if !scopes[n - 1 - depth].borrow().contains_key(bare) {
            return false;
        }
        &scopes[n - depth..]
    } else {
        scopes
    };
    !inner.iter().any(|frame| frame.borrow().contains_key(bare))
}

/// The index, in `scopes`, of the scope `OUTER::` at `depth` names, when that
/// scope lies inside the chain and declares `bare` -- i.e. when the lookup
/// names one definite binding (#10827). `None` for the topic, for a depth that
/// crosses the chain's outermost scope, and for a scope that does not declare
/// the name (the read side answers that one with a constant Nil).
// Cost: O(1).
pub fn outer_target_index(
    scopes: &[impl Borrow<ScopeFrame>],
    bare: &str,
    depth: usize,
) -> Option<usize> {
    let n = scopes.len();
    if depth == 0 || depth >= n || bare == "_" {
        return None;
    }
    let target = n - 1 - depth;
    scopes[target].borrow().contains_key(bare).then_some(target)
}

/// The emit-point slot of the binding `bare` has in the scope at index
/// `target` of `scopes` (see [`outer_target_index`]). `None` unless a
/// shadow-slot build recorded one for every intervening shadow.
// Cost: O(d), d = the number of scopes between the emit point and the target.
pub fn slot_at_index(
    scopes: &[impl Borrow<ScopeFrame>],
    local_map: &HashMap<String, u32>,
    bare: &str,
    target: usize,
) -> Option<u32> {
    let n = scopes.len();
    if target >= n {
        return None;
    }
    resolve_slot(scopes, local_map, bare, n - 1 - target)
}

/// Resolve `OUTERS::` -- packages.rakudoc: "Symbols in any outer lexical scope".
///
/// Where `OUTER` names one scope, `OUTERS` searches outward and stops at the
/// innermost ENCLOSING scope that declares the name; the current scope is
/// excluded, so `my $y = 7; { my $y = 8; say $OUTERS::y }` is 7, not 8. That
/// makes it exactly an `OUTER` at the depth of the first enclosing declaration,
/// so the two share one implementation and only the choice of depth differs.
pub fn resolve_outers(
    scopes: &[impl Borrow<ScopeFrame>],
    local_map: &HashMap<String, u32>,
    bare: &str,
) -> OuterResolution {
    let n = scopes.len();
    for depth in 1..n {
        if scopes[n - 1 - depth].borrow().contains_key(bare) {
            return resolve_outer(scopes, local_map, bare, depth);
        }
    }
    // No enclosing scope of THIS frame declares it. The search continues in the
    // enclosing frame, which is a separate compilation: depth `n` crosses this
    // frame's boundary, which is precisely the case `get_outer_var` resolves
    // against the captured env -- itself an outward cascade, i.e. OUTERS.
    resolve_outer(scopes, local_map, bare, n)
}

/// Resolve `UNIT::` — the OUTERMOST lexical scope of the compilation unit
/// (`$UNIT::x`, `UNIT::<$x>`). `OUTER::` names one scope out; `UNIT::` names the
/// top of the chain: `my $x=1; { my $x=2; { my $x=3; $UNIT::x } }` is 1. That is
/// exactly an `OUTER::` at the maximum in-frame depth (`n - 1`), so the two share
/// one implementation. A `UNIT::` reached from inside a routine (a separate
/// compilation frame) still names the file mainline: the routine's compiler
/// inherits the enclosing scopes into its chain, so the outermost frame here IS
/// the mainline; only when that chain is itself severed does the runtime env walk
/// (depth `n`) take over.
pub fn resolve_unit(
    scopes: &[impl Borrow<ScopeFrame>],
    local_map: &HashMap<String, u32>,
    bare: &str,
    unit_root_index: usize,
) -> OuterResolution {
    let n = scopes.len();
    if n == 0 {
        return OuterResolution::Read {
            depth: 0,
            slot: local_map.get(bare).copied(),
        };
    }
    // The unit's outermost scope sits at `unit_root_index` from the front; the
    // depth that reaches it from the innermost (current) scope is its distance
    // from the end. Guarded so a stale index can never wrap below zero.
    let depth = (n - 1).saturating_sub(unit_root_index);
    resolve_outer(scopes, local_map, bare, depth)
}

/// The compile-time scope chain at one emit point, baked into the code chunk.
///
/// A literal `$OUTER::x` never needs this: the compiler resolves it and emits
/// the answer. It exists for `$::($name)::x`, where the pseudo-package is only
/// known at run time and the VM must therefore ask the question itself -- with
/// the compiler's inputs, not the runtime scope stack, which is dynamic rather
/// than lexical and would give a different (wrong) answer inside a closure.
#[derive(Debug, Clone)]
pub struct LexScopeChain {
    scopes: Vec<ScopeFrame>,
    local_map: HashMap<String, u32>,
    /// Index of the compilation unit's outermost scope (for `UNIT::`), baked in
    /// so the runtime `$::('UNIT')::x` walk stops at the same boundary the
    /// compile-time `$UNIT::x` does — notably one frame past an `EVAL` wrapper.
    unit_root_index: usize,
    /// True when this deref site sits inside an *immediate* block (bare block /
    /// `if` / `for` / `while` body). There an indirect `$::('CALLER')::x` /
    /// `$::('CALLERS')::x` names the lexical parent chain, not the runtime call
    /// stack (which the block never pushed a frame onto) — the same routing the
    /// literal `$CALLER::x` / `$CALLERS::x` spellings get in the compiler.
    caller_lexical: bool,
}

impl LexScopeChain {
    pub fn new(
        scopes: Vec<ScopeFrame>,
        local_map: HashMap<String, u32>,
        unit_root_index: usize,
        caller_lexical: bool,
    ) -> Self {
        Self {
            scopes,
            local_map,
            unit_root_index,
            caller_lexical,
        }
    }

    /// Whether an indirect `CALLER::` / `CALLERS::` at this site resolves
    /// lexically (immediate-block context — see the `caller_lexical` field).
    pub fn caller_is_lexical(&self) -> bool {
        self.caller_lexical
    }

    pub fn resolve_outer(&self, bare: &str, depth: usize) -> OuterResolution {
        resolve_outer(&self.scopes, &self.local_map, bare, depth)
    }

    pub fn resolve_outers(&self, bare: &str) -> OuterResolution {
        resolve_outers(&self.scopes, &self.local_map, bare)
    }

    pub fn resolve_unit(&self, bare: &str) -> OuterResolution {
        resolve_unit(&self.scopes, &self.local_map, bare, self.unit_root_index)
    }

    /// Every name any scope in the chain declares — i.e. every name a lookup
    /// through this chain could possibly land on.
    ///
    /// A literal `$OUTER::x` tells `CompiledCode::compute_free_vars` exactly which
    /// enclosing binding a closure must snapshot under `__mutsu_outer::`. An
    /// indirect `$::($name)::x` names it only at run time, far too late to
    /// snapshot anything, so its site has to claim the whole chain instead. The
    /// over-claim is cheap — a symbolic deref forces a whole-env capture anyway —
    /// while an under-claim silently falls back to the dynamic scope stack.
    pub fn declared_names(&self) -> impl Iterator<Item = &str> {
        // Name order within each frame, not the frame map's hash order: the
        // result is recorded in compiled code (`outer_ref_names`), which must
        // come out the same in every process (ADR-11756 §2.5).
        self.scopes.iter().flat_map(|f| {
            let mut names: Vec<&str> = f.keys().map(String::as_str).collect();
            names.sort_unstable();
            names
        })
    }
}

/// Encoded with every frame and `local_map` in key order, so the encoding of a
/// chain does not depend on the maps' per-instance hash seeds (ADR-11756 §2.4).
impl bincode::Encode for LexScopeChain {
    // Cost: O(n log n), n = locals in the map.
    fn encode<E: bincode::enc::Encoder>(
        &self,
        encoder: &mut E,
    ) -> Result<(), bincode::error::EncodeError> {
        let LexScopeChain {
            scopes,
            local_map,
            unit_root_index,
            caller_lexical,
        } = self;
        (scopes.len() as u64).encode(encoder)?;
        for frame in scopes {
            let mut entries: Vec<(&String, &Option<u32>)> = frame.iter().collect();
            entries.sort();
            entries.encode(encoder)?;
        }
        let mut locals: Vec<(&String, &u32)> = local_map.iter().collect();
        locals.sort();
        locals.encode(encoder)?;
        unit_root_index.encode(encoder)?;
        caller_lexical.encode(encoder)
    }
}

impl bincode::Decode<crate::precomp_codec::DecodeCtx> for LexScopeChain {
    // Cost: O(n), n = size of the chain.
    fn decode<D: bincode::de::Decoder<Context = crate::precomp_codec::DecodeCtx>>(
        decoder: &mut D,
    ) -> Result<Self, bincode::error::DecodeError> {
        let frames = u64::decode(decoder)? as usize;
        let mut scopes = Vec::with_capacity(frames);
        for _ in 0..frames {
            let entries: Vec<(String, Option<u32>)> = bincode::Decode::decode(decoder)?;
            scopes.push(entries.into_iter().collect::<ScopeFrame>());
        }
        let locals: Vec<(String, u32)> = bincode::Decode::decode(decoder)?;
        Ok(LexScopeChain {
            scopes,
            local_map: locals.into_iter().collect(),
            unit_root_index: bincode::Decode::decode(decoder)?,
            caller_lexical: bincode::Decode::decode(decoder)?,
        })
    }
}
bincode::impl_borrow_decode_with_context!(LexScopeChain, crate::precomp_codec::DecodeCtx);
