//! Which free variables a body edits in place through their name.
//!
//! `$z.push(3)`, `$z[0] = 7`, `$z ~~ s/a/b/`, `for $z { $_ = 6 }` and
//! `cas $z, 4, 8` look the container up in the env by the variable's name. In a
//! routine of a package that name can show the caller's variable of the name
//! instead of the one its package body declares, so a call of the routine puts
//! the package's own under the name first
//! (`Interpreter::show_package_variables`, #25789).

use super::{CompiledCode, OpCode, SmartMatchLhs};
use crate::symbol::Symbol;
use crate::value::ValueView;

impl CompiledCode {
    /// Whether the free variable `name` of this code is that of a block which
    /// stands in a package body with a variable of the name too
    /// (`body_block_free`): the package store holds the body's.
    // Cost: O(1) for most code; else O(n), n = such names.
    pub fn means_block_in_package_body(&self, name: Symbol) -> bool {
        self.body_block_free.contains(&name)
    }

    /// Whether only blocks of this body declare the local `name`, and a scope
    /// around the body declares it too, which the rest of the body then means:
    /// `{ my $n = 9 }; $n++`.
    // Cost: O(s), s = such locals, mostly none.
    pub fn local_hides_outer(&self, name: Symbol) -> bool {
        self.hiding_locals.contains(&name)
    }

    /// The free variables that this body, or a closure in it, edits in place
    /// by name, and the arrays and hashes that its closures and subs take along;
    /// sorted by name.
    // Cost: O(1) once settled; the first ask O(n + c + v), n = ops of the body
    // and its closures, c = constants, v = variables taken along.
    pub fn named_edits(&self) -> &[Symbol] {
        self.named_edits.get_or_init(|| self.find_named_edits())
    }

    // Cost: O(n + c) as `named_edits`.
    fn find_named_edits(&self) -> Box<[Symbol]> {
        let mut edits: Vec<Symbol> = Vec::new();
        for op in &self.ops {
            let name_idx =
                match op {
                    OpCode::CallMethodMut {
                        target_name_idx,
                        target_slot: None,
                        ..
                    } => *target_name_idx,
                    // `@z = …` refills the container it finds.
                    OpCode::SetGlobal(name_idx, _)
                    | OpCode::AssignExpr(name_idx, _)
                    | OpCode::LetSave { name_idx, .. }
                    | OpCode::MarkArrayShareSource(name_idx)
                        if self.const_sym(*name_idx).as_str().starts_with(['@', '%']) =>
                    {
                        *name_idx
                    }
                    // `for $z.list { … }` spells a scalar with its sigil.
                    OpCode::TagContainerRef(idx, _) | OpCode::TagContainerRefReversed(idx, _) => {
                        let sym = self.const_sym(*idx);
                        let name = sym.as_str();
                        edits.push(name.strip_prefix('$').map_or(sym, Symbol::intern));
                        continue;
                    }
                    OpCode::DeleteIndexNamed(idx, ..)
                    | OpCode::PostIncrementIndex(idx, ..)
                    | OpCode::PostDecrementIndex(idx, ..)
                    | OpCode::PreIncrementIndex(idx, ..)
                    | OpCode::PreDecrementIndex(idx, ..)
                    | OpCode::IndexAssignExprNamed { name_idx: idx, .. }
                    | OpCode::IndexAssignExprNested { name_idx: idx, .. }
                    | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
                    | OpCode::MultiDimIndexAssign { name_idx: idx, .. }
                    | OpCode::MultiDimIndexAssignNested { name_idx: idx, .. }
                    | OpCode::IndexElemAutoviv { name_idx: idx, .. } => *idx,
                    OpCode::SmartMatchExpr { lhs: Some(lhs), .. } => {
                        if let SmartMatchLhs::Var { name, .. } = lhs.as_ref() {
                            edits.push(Symbol::intern(name));
                        }
                        continue;
                    }
                    // `cas $z, …`, `$z⚛++` and `$z.substr-rw(…) = …` name the
                    // variable in a constant.
                    OpCode::CallFunc { name_idx, .. }
                        if self.const_sym(*name_idx).as_str().starts_with("__mutsu_") =>
                    {
                        edits.extend(self.constants.iter().filter_map(
                            |value| match value.view() {
                                ValueView::Str(name) => Some(Symbol::intern(&name)),
                                _ => None,
                            },
                        ));
                        continue;
                    }
                    _ => continue,
                };
            edits.push(self.const_sym(name_idx));
        }
        // A closure takes along the container that it finds, to read it as well.
        for closure in &self.closure_compiled_codes {
            edits.extend_from_slice(closure.named_edits());
            edits.extend(
                closure
                    .free_var_syms
                    .iter()
                    .filter(|name| name.as_str().starts_with(['@', '%'])),
            );
        }
        edits.retain(|name| self.free_var_syms.contains(name));
        // So does a sub that is declared here.
        for plan in &self.sub_decl_plans {
            edits.extend(
                plan.lexsub_free_aliases
                    .iter()
                    .filter(|free| free.var_slot.is_none() && !free.env_param)
                    .map(|free| free.var)
                    .filter(|name| name.as_str().starts_with(['@', '%'])),
            );
        }
        edits.sort_unstable_by_key(|name| name.as_str());
        edits.dedup();
        edits.into_boxed_slice()
    }
}
