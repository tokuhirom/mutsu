use super::*;
use crate::ast::VarTraitOp;

impl Compiler {
    /// Whether a variable trait names a type (`is List`, `is Tied`, a class
    /// with its own `STORE`) rather than a builtin or user trait word
    /// (`is default`, `is rw`): such a trait may be a custom container, which
    /// is handed the declaration's initializer as written
    /// (`OpCode::StashVarDeclInit`).
    pub(in crate::compiler) fn is_type_named_trait(trait_name: &str) -> bool {
        trait_name
            .chars()
            .next()
            .is_some_and(|c| c.is_ascii_uppercase())
    }

    /// Whether a declaration makes a `%` variable a QuantHash (`is SetHash`):
    /// its store then skips the hash coercion, so that the trait is handed the
    /// initializer as written.
    // Cost: O(t), t = the declaration's traits.
    pub(in crate::compiler) fn declares_quant_hash(
        name: &str,
        traits: &[(String, Option<Expr>)],
    ) -> bool {
        name.starts_with('%')
            && traits.iter().any(|(t, _)| {
                matches!(
                    t.split('[').next().unwrap_or(t),
                    "BagHash" | "SetHash" | "MixHash" | "Bag" | "Set" | "Mix"
                )
            })
    }

    /// The constant naming the first type-named trait of a declaration
    /// (`OpCode::StashVarDeclInit`).
    // Cost: O(t), t = the declaration's traits.
    pub(in crate::compiler) fn type_named_trait_const(
        &mut self,
        traits: &[(String, Option<Expr>)],
    ) -> u32 {
        let name = traits
            .iter()
            .find(|(name, _)| Self::is_type_named_trait(name))
            .map_or("", |(name, _)| name);
        self.code.add_constant(Value::str(name.to_string()))
    }

    /// Declare a fresh array and apply its default before the initializer
    /// expression runs. The later SetLocal assigns into this container and
    /// therefore preserves an explicit Any that came from an inner `[Nil]`.
    /// Shared by the statement-position declaration (`stmt.rs`) and the
    /// expression-position one (`expr_block.rs`), so `(my @a is default(1) =
    /// Nil, Any)` yields the same default-aware container as the statement.
    pub(in crate::compiler) fn emit_default_before_initializer(
        &mut self,
        name_idx: u32,
        slot: u32,
        is_hash: bool,
        default_trait_expr: Option<&Expr>,
    ) {
        self.compile_expr(&if is_hash {
            Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer)
        } else {
            Expr::ArrayLiteral(Vec::new())
        });
        self.code.emit(OpCode::MarkVarDeclContext);
        // `SetLocal` consumes the value it stores, so nothing is left to pop:
        // a `Pop` here discarded whatever an enclosing expression had already
        // pushed (`10 + do { my @a is default(1) = 1; 5 }`, `@r[0] = my @a is
        // default(1) = ...`).
        self.code.emit(OpCode::SetLocal(slot));
        if let Some(arg) = default_trait_expr {
            let escaping = Self::is_closure_literal_arg(arg);
            self.with_escape(escaping, |s| s.compile_expr(arg));
        }
        let trait_name_idx = self.code.add_constant(Value::str("default".to_string()));
        self.code.emit(OpCode::ApplyVarTrait {
            name_idx,
            trait_name_idx,
            has_arg: default_trait_expr.is_some(),
            slot: Some(slot),
            raw_init: false,
            // A container-default seed: `$*SCOPE` is read by user traits only.
            scope: crate::opcode::VarDeclScope::My,
        });
    }

    /// `state @a is default(D) = RHS`: store the initializer into the
    /// container [`Compiler::emit_default_before_initializer`] already
    /// gave its default, then hand that container (not the raw RHS list) to
    /// `StateVarInit`. The store sees the default, so an explicit `Any`
    /// element stays `Any` while a `Nil` one becomes the default. The whole
    /// sequence sits behind the state guard, so it runs on the first entry
    /// only.
    pub(in crate::compiler) fn emit_state_store_into_defaulted(&mut self, slot: u32) {
        self.code.emit(OpCode::MarkExplicitInitializerContext);
        self.code.emit(OpCode::SetLocal(slot));
        self.code.emit(OpCode::GetLocal(slot));
    }

    /// Tell the `StateVarInit` that follows whether the shape of its value is
    /// the declared one (`state @a[2]`) or that of a source whose elements an
    /// array without a shape takes (`state @u = @shaped`). For a scalar the
    /// mark says that an `is default` trait follows, which replaces a `Nil`
    /// (`state $s is default(f())`); without it, `Nil` leaves `Any` there.
    // Cost: O(1).
    pub(in crate::compiler) fn emit_state_shape_mark(
        &mut self,
        name: &str,
        declared: bool,
        default_trait: bool,
    ) {
        let marked = match name.as_bytes().first() {
            Some(b'@') => declared,
            Some(b'%' | b'&') => false,
            _ => default_trait,
        };
        if marked {
            self.code.emit(OpCode::MarkShapedDeclContext);
        }
    }

    /// A step of a lifted variable-trait application (ADR-12131), on a
    /// variable the declaration has already bound; the same `ApplyVarTrait`
    /// a declaration emits in place, or the typed control step around it.
    pub(in crate::compiler) fn compile_var_trait_stmt(&mut self, name: &str, op: &VarTraitOp) {
        use crate::opcode::VarTraitCtl;
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        let slot = self.local_map.get(name).copied();
        let constant = |s: &mut Self, text: &str| s.code.add_constant(Value::str(text.to_string()));
        let ctl = match op {
            VarTraitOp::Apply {
                trait_name,
                arg,
                is_our,
            } => {
                if let Some(arg) = arg {
                    self.compile_var_trait_arg(arg);
                }
                let trait_name_idx = constant(self, trait_name);
                self.code.emit(OpCode::ApplyVarTrait {
                    name_idx,
                    trait_name_idx,
                    has_arg: arg.is_some(),
                    slot,
                    raw_init: false,
                    // A lifted declaration is a plain `my` or `our` one
                    // (`var_trait_lift::liftable_traits`).
                    scope: crate::opcode::VarDeclScope::of(*is_our, false),
                });
                return;
            }
            VarTraitOp::Initializer => {
                self.code.emit(OpCode::MarkExplicitInitializerContext);
                return;
            }
            VarTraitOp::Site(site) => VarTraitCtl::Site(
                site.as_ref()
                    .map(|t| (constant(self, &t.site), constant(self, &t.owner))),
            ),
            VarTraitOp::Replay { site, kind } => VarTraitCtl::Replay {
                site_idx: constant(self, site),
                kind_idx: constant(self, kind),
            },
            VarTraitOp::SeedStash => VarTraitCtl::SeedStash,
            VarTraitOp::SeedRestore => VarTraitCtl::SeedRestore,
            VarTraitOp::CloneDescriptor { from } => VarTraitCtl::CloneDescriptor {
                from_idx: constant(self, from),
                from_slot: self.local_map.get(from.as_str()).copied(),
            },
        };
        self.code.emit(OpCode::VarTraitCtl {
            name_idx,
            ctl,
            slot,
        });
    }
}
