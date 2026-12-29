//! What a piece of code a lifted BEGIN runs reads and calls (ADR-0134,
//! slice 2), as the compiler resolves it ([`super::routines`]).

use crate::ast::Stmt;
use crate::opcode::CompiledCode;
use crate::value::{Value, ValueView};
use std::collections::HashSet;

/// The names a piece of code reads, as the compiler resolves them.
pub(super) struct Scan {
    /// The free variables, read or written.
    pub(super) free: Vec<crate::symbol::Symbol>,
    /// The routines called, qualified or not, or read as `&name`.
    pub(super) callees: HashSet<crate::symbol::Symbol>,
    /// The routines among `callees` read as `&name` rather than only called.
    pub(super) code_reads: HashSet<crate::symbol::Symbol>,
    /// What the code does with each routine it reads as `&name`.
    pub(super) code_uses: super::code_uses::CodeUses,
    /// The code can reach a name dynamically (`EVAL`, `CALLER::`, symbolic
    /// lookup), which neither of the sets above can bound.
    pub(super) reflective: bool,
    /// The routines among `callees` an operator names through its syntax
    /// (`1 plus 2` calls `infix:<plus>`): a word operator's routine, which is
    /// core only if the setting has one of that name.
    pub(super) operator_callees: HashSet<crate::symbol::Symbol>,
    /// The bare words it reads: types, and terms such as a `constant c`.
    pub(super) words: HashSet<crate::symbol::Symbol>,
}

impl Scan {
    pub(super) fn of(stmts: &[Stmt]) -> Scan {
        let (code, fns) = crate::compiler::Compiler::new().compile(stmts);
        let mut free = code.free_var_syms.clone();
        // Compiled on its own, an assignment to a code variable the code does
        // not declare (`&g = { ... }`) is an assignment to a routine name,
        // which names no variable at all.
        for name in super::decls::Mentions::of(stmts).code_var_writes() {
            let sym = crate::symbol::Symbol::intern(&name);
            if !free.contains(&sym) {
                free.push(sym);
            }
        }
        let mut scan = Scan {
            free,
            callees: HashSet::new(),
            code_reads: HashSet::new(),
            code_uses: super::code_uses::CodeUses::of(stmts),
            reflective: false,
            operator_callees: HashSet::new(),
            words: HashSet::new(),
        };
        scan.absorb_code(&code);
        scan.absorb(&fns);
        // The values of an enum are evaluated when it is registered: the
        // compiled code does not hold them.
        let values = enum_value_code(stmts);
        if !values.is_empty() {
            scan.merge(Scan::of(&values));
        }
        scan
    }

    /// The free variables the scanned code reads or writes.
    pub(super) fn free(&self) -> &[crate::symbol::Symbol] {
        &self.free
    }

    /// Fold in what `other`, code the scanned code runs, reads and calls: the
    /// code blocks and interpolations of a pattern it declares.
    // Cost: O(f * g + c), f, g = the free variables of each, c = `other`'s
    // callees.
    pub(super) fn merge(&mut self, other: Scan) {
        for sym in other.free {
            if !self.free.contains(&sym) {
                self.free.push(sym);
            }
        }
        self.callees.extend(other.callees);
        self.code_reads.extend(other.code_reads);
        self.operator_callees.extend(other.operator_callees);
        self.words.extend(other.words);
        self.reflective |= other.reflective;
    }

    /// Fold in the routines declared inside the scanned code. Their bodies are
    /// compiled on their own, so the code's own ops do not hold their calls.
    fn absorb(&mut self, fns: &crate::opcode::CompiledFns) {
        for function in fns.values() {
            self.absorb_code(&function.code);
            if let Some(nested) = &function.compiled_fns {
                self.absorb(nested);
            }
        }
    }

    /// The routine names one chunk refers to: a call (`f(...)`) and a
    /// code-variable read (`&f`, `&f(...)`, `&f.()`). The compiler lists the
    /// latter among the free variables only when an enclosing scope declares
    /// `&f` as a variable, which a routine is not.
    fn absorb_code(&mut self, code: &CompiledCode) {
        self.reflective |= code.needs_reflective_capture;
        self.absorb_ops(code);
    }

    fn absorb_ops(&mut self, code: &CompiledCode) {
        let const_str = |idx: u32| match code.constants.get(idx as usize).map(Value::view) {
            Some(ValueView::Str(s)) => Some(s),
            _ => None,
        };
        for op in &code.ops {
            let read = CompiledCode::op_code_var_read_const_idx(op);
            let called = CompiledCode::op_callee_name_const_idx(op);
            if let crate::opcode::OpCode::GetBareWord(word, _)
            | crate::opcode::OpCode::GetBareWordOverScalar(word, _) = op
                && let Some(word) = const_str(*word)
            {
                self.words.insert(crate::symbol::Symbol::intern(&word));
            }
            if let Some(name) = read.and_then(const_str) {
                self.code_reads.insert(crate::symbol::Symbol::intern(&name));
            }
            for name in read.into_iter().chain(called).filter_map(const_str) {
                let name = crate::symbol::Symbol::intern(&name);
                // A call qualified by a pseudo-package (`MY::helper()`) names a
                // routine in a scope the called-name scan does not look at.
                self.reflective |= is_pseudo_qualified(name);
                self.callees.insert(name);
            }
            // A user variable trait calls the `trait_mod:<is>` routines in
            // scope (`Stmt::VarTrait`'s application, #20166), a `does TYPE`
            // the `trait_mod:<does>` ones, a `will NAME` the
            // `trait_mod:<will>` ones.
            if let crate::opcode::OpCode::ApplyVarTrait { trait_name_idx, .. } = op
                && let Some(name) = const_str(*trait_name_idx)
                && crate::var_trait_lift::is_user_trait(&name)
            {
                self.callees
                    .insert(if crate::ast::routine_trait::does_type(&name).is_some() {
                        crate::sym!("trait_mod:<does>")
                    } else if crate::ast::routine_trait::will_phase(&name).is_some() {
                        crate::sym!("trait_mod:<will>")
                    } else {
                        crate::sym!("trait_mod:<is>")
                    });
            }
            // A word operator (`1 plus 2`) calls its `infix:<...>` routine,
            // which the op names without the category.
            if let crate::opcode::OpCode::InfixFunc { name_idx, .. } = op
                && let Some(name) = const_str(*name_idx)
            {
                let routine = crate::symbol::Symbol::intern(&format!("infix:<{}>", name.as_str()));
                self.callees.insert(routine);
                self.operator_callees.insert(routine);
            }
            // So does a reduction or a meta-operator over one (`[ee] @a`,
            // `@a Zee @b`, `1 Ree 2`), and over a core one, whose routine the
            // unit may extend.
            let meta_base = match op {
                crate::opcode::OpCode::Reduction(idx) => {
                    code.reduction_specs.get(*idx as usize).map(|spec| spec.base)
                }
                crate::opcode::OpCode::MetaOp { op, .. }
                | crate::opcode::OpCode::MetaOpAssign { op, .. }
                | crate::opcode::OpCode::MetaOpNary { op, .. }
                | crate::opcode::OpCode::HyperOp { op, .. } => Some(*op),
                _ => None,
            };
            if let Some(base) = meta_base
                && !matches!(base.as_str(), "" | ",")
                && !base.as_str().starts_with('&')
            {
                let routine = crate::symbol::Symbol::intern(&format!("infix:<{}>", base.as_str()));
                self.callees.insert(routine);
                if !crate::compiled_operator::is_builtin_infix(base.as_str()) {
                    self.operator_callees.insert(routine);
                }
            }
            // `@a»pp` calls `postfix:<pp>` as a method of each element.
            if let crate::opcode::OpCode::HyperMethodCall { name_idx, .. } = op
                && let Some(name) = const_str(*name_idx).filter(|name| name.starts_with("postfix:<"))
            {
                self.callees.insert(crate::symbol::Symbol::intern(&name));
            }
            // `::($name)` finds a routine as readily as a type, which no scan
            // of the names in the code can list.
            self.reflective |= matches!(
                op,
                crate::opcode::OpCode::IndirectTypeLookup { .. }
                    | crate::opcode::OpCode::IndirectTypeLookupStore
                    | crate::opcode::OpCode::IndirectSymbolBind(_)
            );
        }
        // `neg« @a` names its operator in an argument of the lowering's helper.
        if self.callees.contains(&crate::sym!("__mutsu_hyper_prefix")) {
            for symbol in code.constants.iter() {
                if let ValueView::Str(symbol) = symbol.view() {
                    self.callees.insert(crate::symbol::Symbol::intern(&format!("prefix:<{}>", symbol.as_str())));
                }
            }
        }
        // The routine of a metaoperator (`&infix:<Rxy>`, `&prefix:<[xy]>`)
        // calls that of the operator it is made of.
        let made_of: Vec<_> = self
            .callees
            .iter()
            .flat_map(|callee| crate::runtime::undeclared_routines::operator_bases(callee.as_str()))
            .map(|base| crate::symbol::Symbol::intern(&base))
            .collect();
        self.callees.extend(made_of);
        for nested in &code.closure_compiled_codes {
            self.absorb_ops(nested);
        }
    }
}

/// The value expressions of the enums `stmts` declares.
// Cost: O(n), n = size of the values (cloned).
fn enum_value_code(stmts: &[Stmt]) -> Vec<Stmt> {
    let variants = stmts.iter().filter_map(|stmt| match stmt {
        Stmt::EnumDecl { variants, .. } => Some(variants),
        _ => None,
    });
    variants
        .flatten()
        .filter_map(|(_, value)| value.clone().map(Stmt::Expr))
        .collect()
}

/// Whether a called routine is one of the core routines, which run no code the
/// program wrote and so cannot look a name up in the scope that calls them.
/// Any other routine might: an imported one (`throws-like 'helper()'`) or a
/// unit's own (`sub run-it($code) { EVAL $code }`) evaluates its argument where
/// it was called from.
/// A proto's `{*}` is a call too, which dispatches to the candidates in scope,
/// and so is a re-dispatcher (`callsame`, `nextwith`, ...), which the RakuAST
/// frontend lowers to a call where the parser leaves a bare word.
pub(super) fn is_core_routine(name: crate::symbol::Symbol) -> bool {
    !crate::qualified::is_qualified(name)
        && (crate::runtime::Interpreter::is_builtin_function(name.as_str())
            || matches!(
                name.as_str(),
                crate::ast::ONLYSTAR_DISPATCH
                    | "callsame"
                    | "callwith"
                    | "nextsame"
                    | "nextwith"
                    | "samewith"
                    | "nextcallee"
                    | "lastcall"
            ))
}

/// Whether a called name is qualified by a pseudo-package (`MY::helper`,
/// `OUTER::helper`), which names a routine in a scope the bare-name scan does
/// not look at.
pub(super) fn is_pseudo_qualified(name: crate::symbol::Symbol) -> bool {
    crate::qualified::package_parent(name)
        .and_then(|pkg| crate::qualified::package_ancestors(pkg).last())
        .is_some_and(|head| crate::runtime::Interpreter::is_pseudo_package_name(head.as_str()))
}
