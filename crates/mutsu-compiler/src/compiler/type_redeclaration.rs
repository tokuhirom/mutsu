//! `X::Redeclaration` between type declarations of different kinds in one
//! scope: `class S {}; subset S of Int` (#23323).
use super::*;

/// The declarators whose names share one namespace.
#[derive(Clone, PartialEq, Eq)]
pub(super) enum TypeDeclKind {
    Class,
    Role,
    /// With the declaration's site: an expression can compile its operand
    /// twice, which declares nothing anew.
    Subset(u64),
    /// With the names of its values, for the same reason.
    Enum(Vec<String>),
    /// A sigilless `constant`. Two of them are told apart by sigil elsewhere.
    Constant,
}

impl TypeDeclKind {
    /// Whether declaring `self` after `earlier` in the same scope leaves the
    /// name to both. Two classes are checked with their stubs and packages
    /// where a class is compiled; two roles are a role's variants.
    fn may_follow(&self, earlier: &Self) -> bool {
        match (self, earlier) {
            (Self::Class, Self::Class)
            | (Self::Role, Self::Role)
            | (Self::Constant, Self::Constant) => true,
            _ => self == earlier,
        }
    }
}

impl Compiler {
    /// Claim `name` in the current scope for a type declaration. When another
    /// declaration holds it, emit the `X::Redeclaration` and answer `false`.
    // Cost: O(n), n = length of the name.
    pub(super) fn claim_type_name(&mut self, name: &str, kind: TypeDeclKind) -> bool {
        if name.is_empty() || name.starts_with("__ANON_") {
            return true;
        }
        let key = (self.current_package.clone(), name.to_string());
        if let Some(earlier) = self.type_names_current_scope.get(&key)
            && !kind.may_follow(earlier)
        {
            self.emit_redeclaration(name.rsplit("::").next().unwrap_or(name));
            return false;
        }
        self.type_names_current_scope.insert(key, kind);
        true
    }

    /// Emit the throw of `X::Redeclaration` for the symbol `symbol`.
    // Cost: O(1).
    pub(super) fn emit_redeclaration(&mut self, symbol: &str) {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("symbol".to_string(), Value::str(symbol.to_string()));
        attrs.insert("what".to_string(), Value::str_from("symbol"));
        let err = Value::make_instance(Symbol::intern("X::Redeclaration"), attrs);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
    }
}
