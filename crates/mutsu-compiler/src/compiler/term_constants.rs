//! Compile-time side of the term namespace for sigil-less constants
//! (`runtime::term_names`, #9962).
//!
//! A sigil-less `constant b` owns its local slot under the term key `\b`, so a
//! same-named `$b` (a `my`, a parameter) gets a slot of its own and neither
//! declaration can shadow the other. These helpers are the only places the
//! compiler maps between a constant's spelling and its storage key.

use super::Compiler;
use crate::ast::{Expr, Stmt};
use crate::opcode::OpCode;
use crate::value::HostValueExt;
use crate::value::Value;

/// Which of the compiler's sets held a term that a declaration of the same
/// spelling hides ([`Compiler::hide_term`]).
#[derive(Clone)]
pub(super) struct HiddenTerm {
    /// A sigil-less binding of the frame being compiled.
    own: bool,
    /// One of an enclosing frame.
    outer: bool,
    /// A constant of an enclosing frame.
    constant: bool,
    /// What that constant is, when it is known.
    value: Option<Value>,
}

impl Compiler {
    // Cost: O(n) expected, n = candidate names in the caller's environment.
    pub fn seed_eval_outer_term_names(&mut self, names: impl Iterator<Item = String>) {
        self.eval_outer_term_names.extend(names);
    }

    /// The package-store name of an `our` declaration spelled `spelled` whose
    /// lexical storage key is `storage`. An unqualified one (a GLOBAL-scope
    /// `constant b`) IS the lexical key. A constant of a package keeps its term
    /// key (`Pkg::\b`): `Pkg::b` is the package's `$b`.
    // Cost: O(|spelled| + |storage|).
    pub(super) fn qualify_our_storage_name(&self, spelled: &str, storage: &str) -> String {
        let qualified = self.qualify_our_variable_name(spelled);
        if qualified == spelled {
            return storage.to_string();
        }
        if storage.starts_with(crate::term_names::TERM_PREFIX)
            && let Some((package, _)) =
                crate::qualified::split_qualified(crate::symbol::Symbol::intern(&qualified))
        {
            return crate::qualified::qualified(package, crate::symbol::Symbol::intern(storage))
                .as_str()
                .to_string();
        }
        qualified
    }

    /// Give the package its constants declared inside a body (`if 0 { constant
    /// Z = 5 }`, `sub f { constant Z = 5 }`) at the head of the unit: a
    /// constant is set when the program is compiled, whether or not its body
    /// ever runs. Only an initializer the compiler or the prologue evaluated is handled
    /// here; any other one still runs where it is written.
    // Cost: O(n + c²), n = size of `stmts`, c = names of such constants.
    pub(super) fn publish_nested_constants(&mut self, stmts: &[Stmt]) {
        // A type of the unit's own by that name is what the unit reads.
        let types = super::body_scans::declared_type_names(stmts);
        // Two bodies may each declare a constant of the same name: the package
        // keeps the later one, as if set once.
        let mut published: Vec<(String, Value)> = Vec::new();
        let own = super::body_scans::own_constant_names(stmts);
        for decl in super::body_scans::nested_constants(stmts) {
            let Stmt::VarDecl {
                name,
                expr,
                type_constraint: None,
                constant,
                ..
            } = decl
            else {
                continue;
            };
            // A name the setting has too is the setting's outside the body.
            if name.starts_with(['@', '%', '&'])
                || types.contains(name.as_str())
                || own.contains(name.as_str())
                || crate::ast::core_named_type::is_core_type_name(name)
                || mutsu_syntax::rakuast::frontend::is_setting_term(name)
                || matches!(name.as_str(), "X" | "CX" | "Metamodel" | "Rakudo")
            {
                continue;
            }
            // The unit's prologue leaves the value of an initializer it ran.
            let storage = crate::term_names::decl_storage_name(name, *constant);
            let qualified = self.qualify_our_storage_name(name, &storage);
            // The unit's prologue leaves the value of an initializer it ran.
            let value = match expr {
                Expr::Host(value) => value.value().clone(),
                // One of an `EVAL`ed program is in a slot, which is filled once
                // the prologue has run.
                Expr::ZenSlice(slot)
                    if matches!(&**slot, Expr::Var(name)
                        if mutsu_syntax::anon_names::is_begin_value_slot(name)) =>
                {
                    self.note_published_constant(name);
                    self.slot_constants.push((qualified, expr.clone()));
                    continue;
                }
                expr => match self.const_operand_begin_time(expr) {
                    Some(value) => value,
                    None => continue,
                },
            };
            self.note_published_constant(name);
            match published.iter_mut().find(|(name, _)| *name == qualified) {
                Some((_, earlier)) => *earlier = value,
                None => published.push((qualified, value)),
            }
        }
        for (qualified, value) in published {
            let value_idx = self.code.add_constant(value);
            self.code.emit(OpCode::LoadConst(value_idx));
            self.publish_constant(qualified);
        }
    }

    /// An `EVAL`ed program binds a constant it publishes in its own scope, as a
    /// term of its caller is bound there: a type the program declares under
    /// `name` comes first.
    // Cost: O(|name|).
    fn note_published_constant(&mut self, name: &str) {
        if self.in_eval_unit {
            self.eval_outer_term_names.insert(name.to_string());
        }
    }

    /// Publish the constants [`Self::publish_nested_constants`] left for the end
    /// of the unit's prologue.
    // Cost: O(n), n = such constants.
    pub(super) fn publish_slot_constants(&mut self) {
        for (qualified, slot) in std::mem::take(&mut self.slot_constants) {
            self.compile_expr(&slot);
            self.publish_constant(qualified);
        }
    }

    /// Store the value on the stack as the package's constant `qualified`.
    // Cost: O(1).
    fn publish_constant(&mut self, qualified: String) {
        let name_idx = self.code.add_constant(Value::str(qualified));
        self.emit_publish_by_name(name_idx, true);
    }

    /// The local slot of the in-scope sigil-less constant spelled `name`, when
    /// the bareword `name` reads it: the constant is in scope and no sigil-less
    /// binding of the same spelling (`my \b`, a `\b` parameter) is.
    // Cost: O(1) expected.
    pub(super) fn term_constant_slot(&self, name: &str) -> Option<u32> {
        if !self.constant_vars_in_scope.contains(name) || self.sigilless_locals.contains(name) {
            return None;
        }
        self.local_map
            .get(crate::term_names::term_key(name).as_str())
            .copied()
    }

    /// What the bareword `name`, read in the body of the routine this compiler
    /// compiled, denotes in its lexical scope, for the routine's TRIR compile:
    /// the answers `compile_expr` gives a bareword before it falls back to a
    /// run-time lookup by name. A TRIR body that looked such a name up by name
    /// read a same-named `constant` of whatever scope called it.
    // Cost: O(s), s = enclosing lexical scopes.
    pub(super) fn trir_bareword_term(&self, name: &str) -> crate::trir_compile::BarewordTerm {
        use crate::trir_compile::BarewordTerm;
        if let Some(value) = self.constant_value(name) {
            return BarewordTerm::Known(value.clone());
        }
        if self.term_constant_slot(name).is_some()
            || self.enclosing_sigilless.contains(name)
            || self.reads_outer_term_constant(name)
        {
            return BarewordTerm::Binding;
        }
        if let Some(Some(registered)) = self.class_body_type(name)
            && registered.contains('\u{0}')
        {
            return BarewordTerm::Known(Value::package(crate::symbol::Symbol::intern(registered)));
        }
        let declared = self.unit_scoped_type_at_site(name);
        match declared.or_else(|| self.enclosing_declared_type_at_site(name)) {
            Some(registered) => {
                BarewordTerm::Known(Value::package(crate::symbol::Symbol::intern(&registered)))
            }
            None => match self.written_type_word(name) {
                Some(registered) => {
                    BarewordTerm::Written(crate::symbol::Symbol::intern(&registered))
                }
                None => BarewordTerm::ByName,
            },
        }
    }

    /// The registered name of the lexical type `UNIT::errno` names in a routine:
    /// the one the bare `errno` names there. The caller of the routine may
    /// declare another of that name, and a hoisted body is compiled before
    /// `lexical_types_in_scope` has the class.
    // Cost: O(s), s = enclosing lexical scopes.
    pub(super) fn unit_scoped_type_at_site(&self, name: &str) -> Option<String> {
        let bare = name.strip_prefix("UNIT::")?;
        if bare.contains("::") {
            return None;
        }
        self.enclosing_declared_type_at_site(bare)
    }

    /// A type or package declaration (`my class NAME`, `role NAME`) shadows a
    /// same-named sigil-less constant of an enclosing scope for the rest of
    /// its block (#11517): stop reading or inlining the constant, and have a
    /// bareword `NAME` read the type's lexical binding (see
    /// [`Compiler::lexical_type_shadows`]). Only a name that is a visible
    /// constant is recorded; any other bareword keeps `GetBareWord`'s
    /// resolution order.
    // Cost: O(|name|).
    pub(super) fn shadow_constant_with_lexical_type(&mut self, name: &str) {
        if self.scope_declares_term(name) {
            return;
        }
        if self.hide_term(name) {
            self.types_over_terms.insert(name.to_string());
            self.lexical_type_shadows.insert(name.to_string());
        }
    }

    /// Whether `name` is a type of a scope around this place, and a constant of
    /// that spelling belongs to a block that has ended (`{ constant RIS = …; };
    /// { my class RIS { }; RIS }`).
    // Cost: O(1) unless a constant of the name was declared, else O(s), s =
    // scopes.
    pub(super) fn type_outlives_constant(&self, name: &str) -> bool {
        self.constants_declared.contains(name)
            && !self.constant_vars_in_scope.contains(name)
            && self.local_scopes.iter().any(|frame| frame.names_type(name))
    }

    /// The words read as [`Self::types_over_terms`] here, sorted.
    // Cost: O(n log n), n = such words.
    pub(super) fn words_of_types_over_terms(&self) -> Vec<String> {
        let shadows = &self.lexical_type_shadows;
        let words = self.types_over_terms.intersection(shadows);
        let nearer_term = |word: &String| {
            self.sigilless_locals.contains(word)
                || self.enclosing_sigilless.contains(word)
                || self.constant_vars_in_scope.contains(word)
        };
        let mut words: Vec<String> = words.filter(|word| !nearer_term(word)).cloned().collect();
        words.sort_unstable();
        words
    }

    /// Emit the type that the lookup of the constant `name` (`::('Dir')`)
    /// finds, a type of a scope around this frame, as the bare word does;
    /// `false`, with nothing emitted, for any other name.
    // Cost: as `emit_written_type`.
    pub(super) fn emit_looked_up_type(&mut self, name: &Expr) -> bool {
        let Expr::Literal(literal) = name.peel_parens() else {
            return false;
        };
        let crate::ast::LitView::Str(name) = literal.view() else {
            return false;
        };
        name.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && self.type_is_nearer_than_terms(name)
            // The package of `P::I` may be one that a `use` elsewhere loaded.
            && name
                .split_once("::")
                .is_none_or(|(head, _)| self.written_type_word(head).is_some())
            && self.emit_written_type(name)
    }

    /// Whether the constant `name` is that of a type that hides a term here.
    // Cost: O(1) where no type hides a term, else as
    // `words_of_types_over_terms`.
    pub(super) fn names_type_over_term(&self, name: &Expr) -> bool {
        matches!(name.peel_parens(), Expr::Literal(literal)
            if matches!(literal.view(), crate::ast::LitView::Str(name)
                if self.words_of_types_over_terms().iter().any(|word| word == name)))
    }

    /// Whether no sigilless variable `name` hides a type of a scope around
    /// this frame: none is in scope, or a class body nearer than it declares
    /// the type.
    // Cost: O(s), s = scope frames.
    fn type_is_nearer_than_terms(&self, name: &str) -> bool {
        !self.names_sigilless_binding(name) || matches!(self.class_body_type(name), Some(Some(_)))
    }

    /// The types that the lookup of a name known only at run time finds here
    /// ahead of what the running scopes bind, with their registered names:
    /// those that hide a term of their name, and those of the class bodies
    /// around the code, which no running scope lists (#25252).
    // Cost: O(t * s) where a class body or a hidden term is around, t = the
    // types of the scopes, s = scope frames; else O(1).
    fn types_for_indirect_lookup(&self) -> Vec<Value> {
        let hiding = self.words_of_types_over_terms();
        let mut found: std::collections::BTreeMap<String, String> = Default::default();
        for name in self.class_body_types.keys() {
            // A key of an enum is listed by the spelling behind its mark.
            let name = name.trim_start_matches('\u{0}');
            if self.type_is_nearer_than_terms(name)
                && let Some(registered) = self.written_type_word(name)
            {
                found.insert(name.to_string(), registered);
            }
        }
        if !hiding.is_empty() {
            for package in self.packages_here() {
                if hiding.contains(&package.name) {
                    found.insert(package.name, package.full);
                }
            }
        }
        found
            .into_iter()
            .flat_map(|(name, registered)| [Value::str(name), Value::str(registered)])
            .collect()
    }

    /// Emit the lookup of the name on the stack (`::($name)`), telling it
    /// [`Self::types_for_indirect_lookup`].
    // Cost: as `types_for_indirect_lookup`.
    pub(super) fn emit_indirect_type_lookup(&mut self) {
        let types = self.types_for_indirect_lookup();
        let types_idx = (!types.is_empty()).then(|| self.code.add_constant(Value::array(types)));
        self.code.emit(OpCode::IndirectTypeLookup { types_idx });
    }

    /// [`Self::emit_indirect_type_lookup`] for a name that can be a routine's
    /// (`::("&f")`). `name`: the expression that gives it, or its head.
    // Cost: as `emit_indirect_type_lookup` and `emit_code_name_site`.
    pub(super) fn emit_indirect_name_lookup(&mut self, name: &Expr) {
        let known = match name {
            Expr::Literal(name) => name.as_str(),
            _ => None,
        };
        if known.is_none_or(|name| name.starts_with('&')) {
            self.emit_code_name_site();
        }
        self.emit_indirect_type_lookup();
    }

    /// Compile the unit of an `EVAL` where `words` name types that hide the
    /// terms of the same spelling ([`Self::words_of_types_over_terms`]). Called
    /// behind the seeding of those terms.
    // Cost: O(n), n = `words`.
    pub fn seed_types_over_terms(&mut self, words: &[String]) {
        for word in words {
            self.eval_outer_term_names.remove(word);
            self.enclosing_sigilless.remove(word);
            self.types_over_terms.insert(word.clone());
            self.lexical_type_shadows.insert(word.clone());
        }
    }

    /// Whether the innermost scope declares the sigilless variable `name`
    /// itself, by no import. Only an `our \x` can stand beside a type `x` of its
    /// scope, and is what the word `x` means there.
    // Cost: O(|name|).
    fn scope_declares_term(&self, name: &str) -> bool {
        let key = crate::term_names::term_key(name);
        self.sigilless_locals.contains(name)
            && !self.names_imported_term(name)
            && self
                .local_scopes
                .last()
                .is_some_and(|frame| frame.contains_key(key.as_str()))
    }

    /// Whether the innermost scope declares a type `spelled` that its package
    /// holds under the name, where an `our \x` of the scope would be kept.
    // Cost: O(|spelled|).
    pub(super) fn package_symbol_is_a_type(&self, spelled: &str) -> bool {
        self.local_scopes.last().is_some_and(|frame| {
            frame.names_type(spelled)
                && !frame
                    .declared_type(spelled)
                    .is_some_and(|registered| registered.contains('\u{0}'))
        })
    }

    /// [`Self::shadow_constant_with_lexical_type`] for a type declared with
    /// `my` (`lexical`) or for its package. The latter leaves an imported name
    /// alone in `GLOBAL`, where the run time finds the import by it.
    // Cost: O(|name|).
    pub(super) fn shadow_term_with_type(&mut self, name: &str, lexical: bool) {
        if lexical || self.current_package != "GLOBAL" || !self.names_imported_term(name) {
            self.shadow_constant_with_lexical_type(name);
        }
    }

    /// Hide the sigil-less constant or binding `name` of the scopes around a
    /// declaration of the same spelling, until its block ends. Returns whether
    /// there was one. An enum's key needs no more: `GetBareWord` finds the
    /// keys the running code sees ahead of any term.
    // Cost: O(|name|).
    pub(super) fn hide_term(&mut self, name: &str) -> bool {
        let hidden = HiddenTerm {
            own: self.sigilless_locals.remove(name),
            outer: self.enclosing_sigilless.remove(name),
            constant: self.enclosing_term_constants.remove(name),
            value: self.outer_constant_values.remove(name),
        };
        let binding = hidden.own || hidden.outer || hidden.constant || hidden.value.is_some();
        if binding {
            self.hidden_terms.push((name.to_string(), hidden));
        }
        let constant = self.constant_vars_in_scope.remove(name);
        if constant || self.outer_constant_names.contains(name) {
            self.forget_constant(name);
            return true;
        }
        binding
    }

    /// Leave a block that had `depth` entries of [`Compiler::hidden_terms`]
    /// when it was entered: what its declarations hid is visible again.
    // Cost: O(n), n = the declarations of the block that hid a term.
    pub(super) fn restore_hidden_terms(&mut self, depth: usize) {
        for (name, hidden) in self.hidden_terms.split_off(depth) {
            if hidden.own {
                self.sigilless_locals.insert(name.clone());
            }
            if hidden.constant {
                self.enclosing_term_constants.insert(name.clone());
            }
            if let Some(value) = hidden.value {
                self.outer_constant_values.insert(name.clone(), value);
            }
            if hidden.outer {
                self.enclosing_sigilless.insert(name);
            }
        }
    }

    /// [`Self::shadow_constant_with_lexical_type`] for a `my enum` or a
    /// `my subset`, which also shadows a term that an `EVAL`ed program finds
    /// bound around it (a class or a role is read by its type-only key there).
    // Cost: O(|name|).
    pub(super) fn shadow_constant_with_enum_or_subset(&mut self, name: &str) {
        self.shadow_constant_with_lexical_type(name);
        if self.in_eval_unit && self.eval_outer_term_names.contains(name) {
            self.lexical_type_shadows.insert(name.to_string());
        }
    }

    /// Whether the bareword `name` names a sigil-less constant visible here —
    /// declared in this unit or an enclosing one — rather than a sigil-less
    /// binding (`my \b`, a `\b` parameter) of the same spelling.
    // Cost: O(1) expected.
    pub(super) fn names_term_constant(&self, name: &str) -> bool {
        (self.constant_vars_in_scope.contains(name) || self.outer_constant_names.contains(name))
            && !self.sigilless_locals.contains(name)
            && !self.enclosing_sigilless.contains(name)
    }

    /// The enum declaration `stmt` with each value that names a constant of the
    /// scopes around it (`enum E (a => c)`) replaced by what that holds: the
    /// registration evaluates the values in the scope of whoever runs it.
    // Cost: O(d), d = the size of the declaration.
    pub(super) fn with_known_enum_values(&self, stmt: &crate::ast::Stmt) -> crate::ast::Stmt {
        let mut stmt = stmt.clone();
        if let crate::ast::Stmt::EnumDecl { variants, .. } = &mut stmt {
            for value in variants.iter_mut().filter_map(|(_, value)| value.as_mut()) {
                if let crate::ast::Expr::BareWord(name) = value
                    && let Some(known) = self.constant_value(name)
                {
                    *value = crate::ast::Expr::Literal(known.clone().into());
                }
            }
        }
        stmt
    }

    /// Whether the class or role whose body is being compiled may declare the
    /// term `name` itself: a constant, a sigil-less variable, a parameter of the
    /// role or a key of an enum. A `$name` counts too, as the two are not told
    /// apart here.
    // Cost: O(|name| + p), p = the role's type parameters.
    pub(super) fn type_body_declares_term(&self, name: &str) -> bool {
        self.type_body_scope.as_ref().is_some_and(|frame| {
            frame.contains_key(name) || frame.contains_key(&crate::term_names::term_key(name))
        }) || self.role_type_param_names.iter().any(|param| {
            param
                .strip_prefix(crate::term_names::TERM_PREFIX)
                .unwrap_or(param)
                == name
        }) || self.class_body_names_enum_key(name)
    }

    /// Whether the bareword `name` reads a sigil-less constant declared in an
    /// enclosing scope (and not in this one): no binding of this scope takes
    /// the term over — a sigil-less local, a sigil-less binding of an
    /// enclosing scope, or a lexical type that shadows the constant.
    // Cost: O(1) expected.
    pub(super) fn reads_outer_term_constant(&self, name: &str) -> bool {
        self.enclosing_term_constants.contains(name)
            && !self.constant_vars_in_scope.contains(name)
            && !self.sigilless_locals.contains(name)
            && !self.enclosing_sigilless.contains(name)
            && !self.lexical_type_shadows.contains(name)
            && !self.lexical_types_in_scope.contains(name)
    }

    /// Emit a read of the enclosing scope's sigil-less constant whose term
    /// key is `key`: a by-name read whose answer a hidden local of this frame
    /// keeps for the rest of the call (`OpCode::GetLexFree` with
    /// `LexFreeKind::Constant`, ADR-18244 stage B, #18274). A constant cannot
    /// be rebound, so the first read of a call answers for every later one.
    // Cost: O(1) amortized.
    pub(super) fn emit_outer_term_constant_read(&mut self, key: String) {
        let slot = self.alloc_local(&format!("__mutsu_lexfree_{key}"));
        let name_idx = self.code.add_constant(Value::str(key));
        self.code.emit(OpCode::GetLexFree {
            slot,
            name_idx,
            kind: crate::opcode::LexFreeKind::Constant,
        });
    }

    /// Whether a sigil-less assignment target `name` names no local and no
    /// sigil-less binding here or in an enclosing scope. Such a write (an
    /// `EVAL`'d `b = 5`, or one to an enclosing scope's constant) is compiled
    /// against the term key and resolved by the VM. An enclosing `$b` is
    /// another variable (#24333).
    // Cost: O(1) expected.
    pub(super) fn sigilless_target_is_unknown(&self, name: &str) -> bool {
        !name.starts_with(['$', '@', '%', '&', '!', '.', '*', '?', '^'])
            && !crate::str_scan::has_double_colon(name)
            && !self.local_map.contains_key(name)
            && !self.sigilless_locals.contains(name)
            && !self.enclosing_sigilless.contains(name)
    }

    /// Whether the bareword `name` names a sigilless binding (`my \x`, a `\x`
    /// parameter, a `-> \x` pointy parameter) visible here — in this scope or
    /// an enclosing one. Such a binding lives under its term key (ADR-12441).
    // Cost: O(1) expected.
    pub(super) fn names_sigilless_binding(&self, name: &str) -> bool {
        self.sigilless_locals.contains(name) || self.enclosing_sigilless.contains(name)
    }

    /// Whether a lexical `&name` (a `my &name`, a `&name` parameter) is
    /// visible here, in this scope or an enclosing one.
    // Cost: as `amp_binding_state`.
    pub(super) fn names_lexical_code_var(&self, name: &str) -> bool {
        // Not `local_map`, which keeps the names of the blocks that ended
        // (`{ my &foo = { 1 } }; enum E <foo>; foo`).
        self.amp_binding_in_active_scope(name)
            || self.code.outer_code_var_names.contains(&format!("&{name}"))
    }

    /// The storage key of the target of a `name = …` statement whose source
    /// spelled it without a sigil (`Stmt::Assign { target_is_sigilless }`):
    /// the term key when `name` is a sigilless binding (ADR-12441), an
    /// in-scope constant (#9962), or nothing this unit can see (resolved by
    /// the VM); `None` when the plain key stands.
    // Cost: O(|name|).
    pub(super) fn sigilless_assign_target_key(&self, name: &str) -> Option<String> {
        (self.names_sigilless_binding(name)
            || self.names_term_constant(name)
            || self.sigilless_target_is_unknown(name))
        .then(|| crate::term_names::term_key(name))
    }

    /// The storage key of the sigil-less term `name` used as an lvalue root
    /// (`x[0] = 1`): its term key when it names a sigilless binding or a
    /// sigil-less constant, its spelling otherwise.
    // Cost: O(|name|).
    pub(super) fn sigilless_storage_key(&self, name: &str) -> String {
        if self.names_sigilless_binding(name) || self.names_term_constant(name) {
            crate::term_names::term_key(name)
        } else {
            name.to_string()
        }
    }

    /// [`crate::ast::Expr::lvalue_root`] resolved to a storage key: a
    /// sigil-less root goes through [`Compiler::sigilless_storage_key`].
    // Cost: O(w + |name|), w = wrappers peeled.
    pub(super) fn lvalue_root_key(
        &self,
        target: &crate::ast::Expr,
        peel: crate::ast::LvaluePeel,
    ) -> Option<String> {
        Some(match target.lvalue_root(peel)? {
            crate::ast::LvalueRoot::Key(key) => key,
            crate::ast::LvalueRoot::Sigilless(name) => self.sigilless_storage_key(name),
        })
    }

    /// [`Self::lvalue_root_key`] for the root of a subscript ASSIGNMENT
    /// (`b<a> = 3`): a sigil-less root this unit cannot see at all (an
    /// `EVAL`'d assignment over the caller's `my \b`) is written against its
    /// term key, as a `b = 3` statement is
    /// ([`Self::sigilless_assign_target_key`]) and the VM resolves it. Reads and
    /// method-call roots (`Pair.new`) keep the plain key.
    // Cost: O(w + |name|), w = wrappers peeled.
    pub(super) fn assign_root_key(
        &self,
        target: &crate::ast::Expr,
        peel: crate::ast::LvaluePeel,
    ) -> Option<String> {
        Some(match target.lvalue_root(peel)? {
            crate::ast::LvalueRoot::Key(key) => key,
            // The invocant of an enclosing method, seen from a routine or
            // block nested in it: no variable of this frame holds it, so the
            // store goes into the container that reading `self` yields.
            crate::ast::LvalueRoot::Sigilless("self")
                if self.sigilless_target_is_unknown("self") =>
            {
                return None;
            }
            crate::ast::LvalueRoot::Sigilless(name) if self.sigilless_target_is_unknown(name) => {
                crate::term_names::term_key(name)
            }
            crate::ast::LvalueRoot::Sigilless(name) => self.sigilless_storage_key(name),
        })
    }
}
