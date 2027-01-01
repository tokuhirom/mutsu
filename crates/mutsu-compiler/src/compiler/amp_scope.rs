//! Which `&name` reads have no lexical `&name` binding in scope (#10997).
//!
//! A routine runs with its caller's by-name env visible, so the env lookup
//! behind `GetCodeVar` / `CallOnCodeVar` cannot tell "my enclosing scope's
//! `my &g`" from "my caller's `my &g`". The compiler can: it knows every scope
//! enclosing the read site. When none of them binds `&g`, the read names the
//! routine declared as `g`, and the VM must not substitute a caller's binding
//! for it (`Interpreter::imported_amp_over_inherited`).

use super::Compiler;
use crate::ast::Expr;
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The infix operators that rakudo compiles itself, whatever routine of that
/// name is in scope: their right side runs on demand, or not at all.
// Cost: O(1).
fn is_special_form_infix(text: &str) -> bool {
    matches!(
        text,
        "&&" | "||"
            | "//"
            | "^^"
            | "~~"
            | "and"
            | "or"
            | "xor"
            | "ff"
            | "^ff"
            | "ff^"
            | "^ff^"
            | "fff"
            | "^fff"
            | "fff^"
            | "^fff^"
    )
}

/// Whether the parser writes the infix operator `text` as the token `op`.
// Cost: O(1).
fn token_spells_infix(op: &TokenKind, text: &str) -> bool {
    match op {
        // A word operator without a token of its own (`o`, `x`) is spelled by
        // an identifier.
        TokenKind::Ident(word) => word == text,
        TokenKind::FatArrow => text == "=>",
        TokenKind::BitShiftLeft => text == "+<",
        TokenKind::BitShiftRight => text == "+>",
        TokenKind::StrShiftLeft => text == "~<",
        TokenKind::StrShiftRight => text == "~>",
        TokenKind::StrBitAnd => text == "~&",
        TokenKind::StrBitOr => text == "~|",
        TokenKind::StrBitXor => text == "~^",
        TokenKind::BoolBitAnd => text == "?&",
        TokenKind::BoolBitOr => text == "?|",
        TokenKind::BoolBitXor => text == "?^",
        TokenKind::DotDot => text == "..",
        TokenKind::DotDotCaret => text == "..^",
        TokenKind::CaretDotDot => text == "^..",
        TokenKind::CaretDotDotCaret => text == "^..^",
        TokenKind::SetDiff => text == "(-)",
        TokenKind::SetSubset => text == "(<=)",
        TokenKind::SetSuperset => text == "(>=)",
        TokenKind::SetStrictSubset => text == "(<)",
        TokenKind::SetStrictSuperset => text == "(>)",
        TokenKind::AndThen => text == "andthen",
        TokenKind::OrElse => text == "orelse",
        TokenKind::NotAndThen => text == "notandthen",
        _ => crate::parser::infix_spelling_to_token(text).as_ref() == Some(op),
    }
}

/// The temporaries of [`Compiler::routine_operator_in_scope`].
const META_ROUTINE: &str = "&__mutsu_meta_routine_";

impl Compiler {
    /// Remember that `name` (a local being allocated) is a `&infix:<op>`
    /// lexical, so `compile_expr_binary` knows to look for it (#16967).
    // Cost: O(1) for any other name.
    pub(super) fn note_lexical_infix(&mut self, name: &str) {
        if let Some(op) = name
            .strip_prefix("&infix:<")
            .and_then(|rest| rest.strip_suffix('>'))
            && !self.lexical_infix_ops.iter().any(|known| known == op)
        {
            self.lexical_infix_ops.push(op.to_string());
        }
    }

    /// The name (`infix:<op>`) of the `&infix:<op>` lexical that `op` resolves
    /// to here, if a visible parameter or `my &infix:<op>` shadows the builtin
    /// operator: Raku resolves an operator lexically (#16967).
    // Cost: O(k * s), k = distinct `&infix:` lexicals declared (0 almost
    // always, which exits first), s = scopes in the chain.
    pub(super) fn lexical_infix_callable(&self, op: &TokenKind) -> Option<String> {
        self.lexical_infix_ops
            .iter()
            .filter(|text| token_spells_infix(op, text))
            .find_map(|text| self.visible_lexical_infix(text))
    }

    /// [`Self::lexical_infix_callable`] for an operator the parser kept by its
    /// spelling (`Expr::InfixFunc`), as it does once a `&infix:<op>` is
    /// declared (#23987).
    // Cost: O(k + s), k and s as above.
    pub(super) fn lexical_infix_named(&self, text: &str) -> Option<String> {
        self.lexical_infix_ops
            .iter()
            .any(|known| known == text)
            .then(|| self.visible_lexical_infix(text))
            .flatten()
    }

    /// `left op right` as the call `infix:<op>(left, right)`, when `op` is an
    /// operator the language does not have. The parser accepts such a spelling
    /// only where the routine is declared, and no core candidate competes for
    /// it, so the operator form is that call and takes the call's fast paths.
    ///
    /// `None` leaves it to `OpCode::InfixFunc`: any other operator, an operand
    /// a call's argument list reads otherwise (a named argument, a slip), and
    /// a routine the operator has its own lookup for (one an enclosing block
    /// declares, or that its `use` may import).
    // Cost: O(n + c + e), n = the spelling's length, c = enclosing
    // `use`-blocks, e = enclosing routines; plus a copy of the operands.
    pub(super) fn new_infix_call(&self, op: &str, left: &Expr, right: &Expr) -> Option<Expr> {
        let reads_as_other_argument = |operand: &Expr| match operand {
            Expr::Binary { op, .. } => matches!(op, TokenKind::FatArrow),
            Expr::Unary { op, .. } => matches!(op, TokenKind::Pipe),
            Expr::Literal(value) => value.pair_value().is_some(),
            _ => false,
        };
        if !crate::compiled_operator::is_new_infix(op)
            || reads_as_other_argument(left)
            || reads_as_other_argument(right)
        {
            return None;
        }
        let name = Symbol::intern(&format!("infix:<{op}>"));
        let may_be_imported = |id: &Symbol| self.use_set_may_bind(*id, name);
        if self.reads_enclosing_lexsub(name)
            || self.lexical_import_chain.iter().any(may_be_imported)
        {
            return None;
        }
        Some(Expr::Call {
            name,
            args: vec![left.clone(), right.clone()],
            listop: false,
        })
    }

    /// The operator of a metaoperator (`Z+`, `R+=`, `>>+>>`, `[\+]`) spelled
    /// as the routine a visible `&infix:<op>` lexical makes of it: `RX+` is
    /// `RX[&infix:<+>]` (#23987).
    // Cost: O(k + s + l), k and s as above, l = the operator's length.
    pub(super) fn lexical_meta_operator(&self, op: &str) -> Option<String> {
        if self.lexical_infix_ops.is_empty() || op.contains('&') && op.contains("infix:<") {
            return None;
        }
        let base = op.trim_start_matches(['\\', 'R', 'X', 'Z']);
        let metas = &op[..op.len() - base.len()];
        let (name, assigns) = match self.lexical_infix_named(base) {
            Some(name) => (name, ""),
            None => (self.lexical_infix_named(base.strip_suffix('=')?)?, "="),
        };
        Some(format!("{metas}&{name}{assigns}"))
    }

    /// The operator `op` of a hyper or a reduction over a routine (`&f`,
    /// `\\&f`, `R&f`), respelled over a temporary that holds the `&f` in scope
    /// here. These read `&f` by name when they run, which finds the frame's
    /// first `&f` slot, not that of an inner block (#23999). `None` when the
    /// name finds the right one. A scan always takes the temporary.
    // Cost: O(n), n = locals of the frame.
    pub(super) fn routine_operator_in_scope(&mut self, op: &str) -> Option<String> {
        let at = op.find('&')?;
        let (metas, name) = op.split_at(at);
        // `\\&&` scans with the operator `&&`, not with a routine.
        let names_routine = name[1..].starts_with(|c: char| c.is_alphabetic() || c == '_');
        if !metas.chars().all(|c| matches!(c, '\\' | 'R'))
            || !names_routine
            || name.starts_with(META_ROUTINE)
        {
            return None;
        }
        let first = self.code.locals.iter().position(|local| local == name);
        let slot = self.local_map.get(name).copied();
        let inner = slot.is_some_and(|slot| first != Some(slot as usize));
        if !inner && !metas.starts_with('\\') {
            return None;
        }
        let temp = format!("{META_ROUTINE}{}", self.tmp_counter);
        self.tmp_counter += 1;
        let temp_slot = self.alloc_local(&temp);
        self.compile_expr(&Expr::CodeVar(name[1..].to_string()));
        self.code.emit(OpCode::SetLocal(temp_slot));
        Some(format!("{metas}{temp}"))
    }

    /// Record that this code calls the `&infix:<op>` lexical `name`, for a
    /// recompile of its body away from the enclosing scopes
    /// ([`Self::seed_enclosing_terms_from`]).
    // Cost: O(b), b = the lexical `&name` reads recorded so far.
    pub(super) fn note_lexical_infix_call(&mut self, name: &str) {
        let sym = Symbol::intern(name);
        if !self.code.bound_amp_reads.contains(&sym) {
            self.code.bound_amp_reads.push(sym);
        }
    }

    /// `infix:<text>` when a `&infix:<text>` lexical is visible here and the
    /// operator is one that a routine can replace.
    // Cost: O(s + r), s = scopes in the chain, r = active routine declarations.
    fn visible_lexical_infix(&self, text: &str) -> Option<String> {
        if is_special_form_infix(text) {
            return None;
        }
        let name = format!("infix:<{text}>");
        let key = format!("&{name}");
        // `constant &infix:<b> := &infix:<a>; multi sub infix:<b>(...) {...}`:
        // the scope's `multi`s are further candidates of the operator, which
        // the dispatch by name finds.
        let level = self
            .local_scopes
            .iter()
            .rposition(|frame| frame.contains_key(&key));
        if let Some(level) = level.map(|index| index + 1) {
            let sym = Symbol::intern(&name);
            if self.scope_routine_decls.contains(&(level, sym)) {
                return None;
            }
        }
        (self.amp_binding_in_active_scope(&name)
            || self.prebound_amp_params.contains(&key)
            // A method body's only view of the enclosing `my &infix:<op>`
            // (it inherits no scope chain, #22172).
            || (self.lexically_in_method && self.code.outer_code_var_names.contains(&key))
            || (self.local_scopes.is_empty() && self.local_map.contains_key(&key)))
        .then_some(name)
    }

    /// Record `name` in `CompiledCode::unscoped_amp_reads` when this `&name`
    /// read site provably sees no lexical `&name`: no `&name` local in this
    /// frame (including a closed sibling block's -- `local_map` is monotonic,
    /// which only makes the test more conservative), none in an active or
    /// enclosing scope, none among the `&`-lexicals active in the enclosing
    /// compilations (`outer_code_var_names` -- a method body's only view of
    /// them, since it does not inherit `enclosing_scopes`), no class-body
    /// static `&name`, and no role `&name` type parameter.
    ///
    /// `enclosing_local_names` is deliberately not consulted: it is built from
    /// the enclosing frames' monotonic `local_map`, so it still lists a `my &g`
    /// of an already-closed sibling block -- exactly the caller-side binding
    /// this check exists to see past.
    ///
    /// Recorded only when `lexical_scope_known`: a body compiled out of its
    /// context does not see its enclosing scopes, so "no binding seen" proves
    /// nothing there.
    ///
    /// Cost: O(s), s = scopes in the chain (one hashed probe per scope).
    pub(super) fn note_unscoped_amp_read(&mut self, name: &str) {
        if !name.starts_with(|c: char| c.is_alphabetic() || c == '_') || name.contains(':') {
            return;
        }
        // A binding the active scopes hold is proof the read is lexical even
        // when the enclosing scopes were not seen (`lexical_scope_known`),
        // which only the negative proof below needs. `bound` below
        // over-approximates (a closed sibling block's `&name` still counts),
        // so only the active scopes count here. A body with no scope frame of
        // its own (a pointy block's parameters) has no closed sibling either,
        // so its `local_map` is exactly its active bindings.
        let key = format!("&{name}");
        if self.amp_binding_in_active_scope(name)
            || (self.local_scopes.is_empty() && self.local_map.contains_key(&key))
            || self.prebound_amp_params.contains(&key)
        {
            let sym = Symbol::intern(name);
            if !self.code.bound_amp_reads.contains(&sym) {
                self.code.bound_amp_reads.push(sym);
            }
        }
        if !self.lexical_scope_known {
            return;
        }
        let bound = self.local_map.contains_key(&key)
            || self.amp_binding_in_active_scope(name)
            || self.code.outer_code_var_names.contains(&key)
            || self.class_body_static_code_vars.contains(&key)
            || self
                .role_param_scope
                .as_ref()
                .is_some_and(|frame| frame.contains_key(&key));
        if bound {
            return;
        }
        let sym = Symbol::intern(name);
        if !self.code.unscoped_amp_reads.contains(&sym) {
            self.code.unscoped_amp_reads.push(sym);
        }
    }

    /// Seed the `&`-lexicals visible at an `EVAL` call site, so a routine or
    /// closure the EVAL'd text declares records a read of one (`&g()`, a bare
    /// `g()`) as a capture, exactly as it would written inline (#11154). The
    /// EVAL compiler is fresh and cannot see the caller's scopes; the caller
    /// passes the names from its env instead.
    ///
    /// Cost: O(n), n = `names`.
    pub fn seed_outer_code_var_names(&mut self, names: impl IntoIterator<Item = String>) {
        self.code.outer_code_var_names.extend(names);
    }

    /// Seed the enclosing variables that a nested block of this body hides
    /// with a declaration of its own, from the closure compile `origin` of the
    /// same body: past that block the name is the enclosing variable again
    /// (`gather { { my $x = 5 }; take $x }`), which a fresh compiler of the
    /// body alone takes for the block's slot (#23440). The variables of a
    /// routine around the body are seeded too, for the closures it makes.
    // Cost: O(f + o), f = such names (almost always none), o = ops of `origin`.
    pub fn seed_enclosing_variables_from(&mut self, origin: &crate::opcode::CompiledCode) {
        self.enclosing_local_names.extend(
            origin
                .forced_free_var_syms
                .iter()
                .map(|sym| sym.as_str().to_string()),
        );
        self.body_block_names.extend(
            origin
                .body_block_free
                .iter()
                .map(|sym| sym.as_str().to_string()),
        );
        self.routine_scoped_names.extend(
            origin
                .routine_scoped_free
                .iter()
                .map(|sym| sym.as_str().to_string()),
        );
        // And those that only an `EVAL` in the body can name.
        self.routine_scoped_names.extend(
            origin
                .evalled_routine_names()
                .into_iter()
                .map(|sym| sym.as_str().to_string()),
        );
        // A word that `origin` reads beside a `$`-variable of its name.
        self.types_beside_scalars
            .extend(origin.ops.iter().filter_map(|op| match op {
                OpCode::GetBareWordOverScalar(idx, _) => {
                    origin.constants[*idx as usize].as_str().map(str::to_string)
                }
                _ => None,
            }));
    }

    /// Seed the `&name` variables of the code around a body that is compiled
    /// on its own (the code block of a regex), which may assign to them.
    // Cost: O(n), n = `names`.
    pub fn seed_enclosing_code_vars<'n>(&mut self, names: impl IntoIterator<Item = &'n String>) {
        self.enclosing_local_names
            .extend(names.into_iter().cloned());
    }

    /// Compile the code as a statement of a role body that composition runs
    /// on its own: a role body is a scope between its routines and the
    /// program scope, so a `sub` it declares does not link to the program
    /// scope (`CompiledCode::outer_is_unit`), as a role method does not.
    // Cost: O(1).
    pub fn enter_role_body(&mut self) {
        self.in_role_body = true;
        self.in_role_code = true;
    }

    /// Seed a recompile of `origin`'s body with the terms it reads from its
    /// enclosing scopes: a free variable under a term key (`\c`, a
    /// sigilless binding, ADR-12441) makes the recompiled bare `c` that
    /// binding, as it was in `origin`, instead of a bareword lookup.
    // Cost: O(f + a), f = `origin`'s free variables, a = its `&name` reads.
    pub fn seed_enclosing_terms_from(&mut self, origin: &crate::opcode::CompiledCode) {
        for sym in &origin.free_var_syms {
            sym.with_str(|key| {
                if let Some(term) = crate::term_names::term_spelling(key) {
                    self.enclosing_sigilless.insert(term.to_string());
                }
            });
        }
        self.enclosing_imported_terms
            .extend(origin.type_term_names.iter().cloned());
        self.seed_constants_over_terms(&origin.constants_over_terms);
        self.seed_eval_code_vars_from(origin);
        // A `&name` of an enclosing scope hides an imported routine of that
        // name here as it did in `origin` (#23665).
        for name in &origin.bound_amp_reads {
            let key = format!("&{}", name.as_str());
            self.note_lexical_infix(&key);
            self.prebound_amp_params.push(key);
        }
    }

    /// Record which of the enclosing terms this closure reads name a type (an
    /// imported term, a `constant` of a type), for
    /// [`Self::seed_enclosing_terms_from`].
    // Cost: O(f), f = the closure's free variables.
    pub(super) fn record_type_term_reads(&mut self) {
        let mut names = std::collections::HashSet::new();
        for sym in &self.code.free_var_syms {
            sym.with_str(|key| {
                if let Some(term) = crate::term_names::term_spelling(key)
                    && self.bareword_names_type(&Expr::BareWord(term.to_string()))
                {
                    names.insert(term.to_string());
                }
            });
        }
        self.code.type_term_names = names;
    }
}
