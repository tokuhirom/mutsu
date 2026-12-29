//! Compile package trait arguments through the ordinary expression pipeline.

use super::*;
use crate::ast::will_complain;

/// The declaration whose traits run once.
#[derive(Clone, Copy)]
pub(super) struct TraitSite {
    pub(super) decl_id: u64,
    /// Whether this is the shell that runs ahead of the code around it.
    pub(super) shell: bool,
}

impl Compiler {
    /// Evaluate the initializer once. Each application consumes its own
    /// argument and keeps the value for the next application and the store.
    // Cost: O(n), n = size of the initializer and trait expressions.
    pub(super) fn compile_constant_traits(
        &mut self,
        value: &Expr,
        symbol: &str,
        traits: Vec<(&str, &Expr)>,
    ) {
        self.compile_expr(value);
        let symbol_idx = self.code.add_constant(Value::str(symbol.to_string()));
        for (key, argument) in traits {
            let trait_idx = self.code.add_constant(Value::str(key.to_string()));
            self.compile_expr(argument);
            self.code.emit(OpCode::ApplyConstantTrait {
                symbol_idx,
                trait_idx,
            });
        }
    }

    /// `also is TRAIT;` among the statements of a `unit module M;`: the trait
    /// is applied to `M` where the statement stands, after the `use`s and the
    /// `trait_mod:<is>` candidates in front of it.
    // Cost: O(a), a = size of the trait's argument.
    pub(super) fn compile_unit_package_also(&mut self, stmt: &Stmt) {
        if let Some(applied) = crate::parser::stmt_also_is(stmt) {
            let package = Value::str(self.current_package.clone());
            let package_idx = self.code.add_constant(package);
            self.emit_package_traits(Some(package_idx), &[applied], None);
        }
    }

    /// Apply `traits` to the package `package_idx` names, or to the type object
    /// on top of the stack, which stays. With a `site` they run once for the
    /// declaration, their arguments included.
    // Cost: O(t + a), t = traits, a = size of their arguments.
    pub(super) fn emit_package_traits(
        &mut self,
        package_idx: Option<u32>,
        traits: &[(String, Option<Expr>)],
        site: Option<TraitSite>,
    ) {
        // A `will complain` block belongs to each registration.
        let (complaints, traits): (Vec<_>, Vec<_>) = traits
            .iter()
            .partition(|(name, _)| will_complain::is_entry(name));
        for (name, argument) in complaints {
            self.emit_package_trait(package_idx, name, argument.as_ref());
        }
        if traits.is_empty() {
            return;
        }
        let done = site.filter(|site| site.decl_id != 0).map(|site| {
            let decl_id = Value::int(site.decl_id.cast_signed());
            let site_idx = self.code.add_constant(decl_id);
            self.code.emit(OpCode::ClaimTypeTraits {
                site_idx,
                shell: site.shell,
            });
            self.code.emit(OpCode::JumpIfFalse(0))
        });
        for (name, argument) in traits {
            self.emit_package_trait(package_idx, name, argument.as_ref());
        }
        if let Some(done) = done {
            self.code.patch_jump(done);
        }
    }

    // Cost: O(a), a = size of the argument.
    fn emit_package_trait(
        &mut self,
        package_idx: Option<u32>,
        name: &str,
        argument: Option<&Expr>,
    ) {
        match argument {
            Some(argument) => self.compile_expr(argument),
            None => {
                self.code.emit(OpCode::LoadTrue);
            }
        }
        let trait_idx = self.code.add_constant(Value::str(name.to_string()));
        self.code.emit(OpCode::ApplyPackageTrait {
            package_idx,
            trait_idx,
            explicit_argument: argument.is_some(),
        });
    }

    /// Hand the enum just registered to the user traits of its declaration.
    /// `package` is its full name in the shell; the declaration itself reads
    /// its own name.
    // Cost: O(t + a), t = traits, a = size of their arguments.
    pub(super) fn emit_enum_traits(&mut self, stmt: &Stmt, package: Option<&str>) {
        let Stmt::EnumDecl {
            name,
            custom_traits,
            decl_id,
            ..
        } = stmt
        else {
            return;
        };
        // rakudo takes these on an enum, where they change nothing.
        let traits: Vec<_> = custom_traits
            .iter()
            .filter(|(name, _)| {
                !matches!(
                    name.as_str(),
                    "rw" | "DEPRECATED" | crate::ast::DECLARED_EARLY_MARKER
                )
            })
            .cloned()
            .collect();
        if traits.is_empty() {
            return;
        }
        let site = TraitSite {
            decl_id: *decl_id,
            shell: package.is_some(),
        };
        // No term names a nameless enum.
        let nameless = name.as_str().is_empty().then_some("");
        match package.or(nameless) {
            Some(package) => {
                let idx = self.code.add_constant(Value::str(package.to_string()));
                self.emit_package_traits(Some(idx), &traits, Some(site));
            }
            None => {
                self.compile_expr(&Expr::BareWord(name.resolve().to_string()));
                self.emit_package_traits(None, &traits, Some(site));
                self.code.emit(OpCode::Pop);
            }
        }
    }
}
