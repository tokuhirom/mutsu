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

    /// Refuse a class or role body that declares one lexical routine twice
    /// (`my method m { }; my method m { }`): emit the `X::Redeclaration` and
    /// answer `false`. Two `sub`s are checked where the body registers them.
    // Cost: O(s), s = statements of `body`.
    pub(super) fn check_body_lexical_methods(&mut self, body: &[Stmt]) -> bool {
        // The name, and whether a `sub` declared it.
        let mut declared: std::collections::HashMap<Symbol, bool> = Default::default();
        for stmt in body {
            let (name, by_sub) = match stmt {
                Stmt::MethodDecl {
                    name,
                    name_expr: None,
                    is_my,
                    is_our,
                    multi: false,
                    body,
                    ..
                } if (*is_my || *is_our) && !Self::is_stub_class_body(body) => (*name, false),
                Stmt::SubDecl {
                    name,
                    multi: false,
                    body,
                    supersede: false,
                    ..
                } if !Self::is_stub_class_body(body) => (*name, true),
                _ => continue,
            };
            if name.as_str().is_empty() {
                continue;
            }
            match declared.insert(name, by_sub) {
                Some(earlier_by_sub) if !(earlier_by_sub && by_sub) => {
                    let what = if by_sub { "routine" } else { "method" };
                    self.emit_redeclaration_of(what, name.as_str());
                    return false;
                }
                _ => {}
            }
        }
        true
    }

    /// The package-scoped types that `body` declares, with whether each is a
    /// role. A stub declares nothing yet.
    // Cost: O(s), s = statements of `body`.
    pub(super) fn body_types(body: &[Stmt]) -> Vec<(Symbol, bool)> {
        body.iter()
            .filter_map(|stmt| match stmt {
                Stmt::ClassDecl {
                    name,
                    body,
                    is_lexical: false,
                    ..
                } if !Self::is_stub_class_body(body) => Some((*name, false)),
                Stmt::RoleDecl {
                    name,
                    body,
                    is_lexical: false,
                    ..
                } if !Self::is_stub_class_body(body) => Some((*name, true)),
                _ => None,
            })
            .collect()
    }

    /// Refuse an `augment class` whose `body` declares a type the class
    /// already has (`class A { class B { } }; augment class A { class B { } }`):
    /// emit the `X::Redeclaration` and answer `false`. Two roles of one name
    /// are variants of it.
    // Cost: O(s + t^2), s = statements of `body`, t = types the class declares.
    pub(super) fn check_augment_types(&mut self, class: &str, body: &[Stmt]) -> bool {
        let added = Self::body_types(body);
        if added.is_empty() {
            return true;
        }
        let key = if crate::qualified::is_global_package(Symbol::intern(&self.current_package)) {
            class.to_string()
        } else {
            crate::qualified::qualified_text(&self.current_package, class).to_string()
        };
        let held = self.augmentable_types.entry(key).or_default();
        let again = added
            .iter()
            .find(|(name, role)| held.iter().any(|(n, r)| n == name && !(*r && *role)))
            .copied();
        match again {
            Some((name, _)) => {
                self.emit_redeclaration(name.as_str());
                false
            }
            None => {
                held.extend(added);
                true
            }
        }
    }

    /// Emit the throw of `X::Redeclaration` for the symbol `symbol`.
    // Cost: O(1).
    pub(super) fn emit_redeclaration(&mut self, symbol: &str) {
        self.emit_redeclaration_of("symbol", symbol);
    }

    // Cost: O(1).
    fn emit_redeclaration_of(&mut self, what: &str, symbol: &str) {
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("symbol".to_string(), Value::str(symbol.to_string()));
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        let err = Value::make_instance(Symbol::intern("X::Redeclaration"), attrs);
        let idx = self.code.add_constant(err);
        self.code.emit(OpCode::LoadConst(idx));
        self.code.emit(OpCode::Die {
            user_throw: false,
            list_arg: false,
        });
    }
}
