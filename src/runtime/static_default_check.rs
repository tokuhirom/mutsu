//! A parameter's default that no call could bind, judged on the program's
//! text (#24162): `class A { subset P of Int; method m(P $y = "x") { } }`.
//! The type and the default are looked up in the declarations in scope, so a
//! method, a block and an `EVAL`'s own subset are judged as a sub is.
//!
//! What the text does not tell -- a name from outside the unit, a computed
//! default, the `where` of a subset, a role -- is left to the call.

use crate::ast::{Expr, LitView, Literal, ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_param, walk_stmt, walk_stmts};
use crate::builtin_types::ancestry::builtin_type_is_a;
use crate::builtin_types::catalog::builtin_type_mro_strs;
use crate::value::{RuntimeError, RuntimeErrorCode, Value, ValueMap};
use std::collections::HashMap;

/// Refuses the first default of the unit that does not fit its parameter.
// Cost: O(n * d), n = size of the unit's AST, d = scopes open at a parameter
// with a default.
pub(crate) fn check_static_defaults(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    let mut check = StaticDefaults {
        scopes: vec![HashMap::new()],
        packages: Vec::new(),
        line: 0,
        found: None,
    };
    walk_stmts(&mut check, stmts);
    check.found.map_or(Ok(()), Err)
}

/// What a name declared in the unit is.
enum Declared {
    /// A subset of the named type.
    Subset(String),
    /// A class or an enum: a type of its own.
    Type,
    /// A constant whose value the text shows.
    Constant(Known),
    /// Anything else.
    Other,
}

/// A default the text shows.
#[derive(Clone)]
enum Known {
    Literal(Literal),
    /// A core type object.
    Type(String),
    /// A list of literals (`<a b>`).
    List(Vec<Literal>),
}

impl Known {
    /// The name of its type, `None` for a kind that is not judged.
    // Cost: O(1).
    fn type_name(&self) -> Option<&str> {
        match self {
            Known::Literal(literal) => match literal.view() {
                LitView::Int(_) | LitView::BigInt(_) => Some("Int"),
                LitView::Num(_) => Some("Num"),
                LitView::Rat(..) => Some("Rat"),
                LitView::Bool(_) => Some("Bool"),
                LitView::Str(_) => Some("Str"),
                LitView::Nil => Some("Nil"),
                _ => None,
            },
            Known::Type(name) => Some(name),
            Known::List(_) => Some("List"),
        }
    }

    /// The value and its gist.
    // Cost: O(s), s = size of the value.
    fn shown(&self) -> (Value, String) {
        match self {
            Known::Literal(literal) => {
                let value = Value::from(literal.clone());
                let shown = match literal.view() {
                    LitView::Nil => "Nil".to_string(),
                    _ => literal.to_string_value(),
                };
                (value, shown)
            }
            Known::Type(name) => (
                Value::package(crate::symbol::Symbol::intern(name)),
                format!("({name})"),
            ),
            Known::List(items) => {
                let words: Vec<String> = items.iter().map(Literal::to_string_value).collect();
                let values = items.iter().cloned().map(Value::from).collect();
                (Value::comma_list(values), format!("({})", words.join(" ")))
            }
        }
    }
}

struct StaticDefaults {
    /// The declarations of each open statement list, innermost last.
    scopes: Vec<HashMap<String, Declared>>,
    /// The full names of the packages the walk is in, innermost last. The
    /// parser spells a type of theirs with it (`A::P`).
    packages: Vec<String>,
    line: i64,
    found: Option<RuntimeError>,
}

impl StaticDefaults {
    // Cost: O(d), d = open scopes and packages.
    fn lookup(&self, name: &str) -> Option<&Declared> {
        let find = |name: &str| self.scopes.iter().rev().find_map(|scope| scope.get(name));
        find(name).or_else(|| {
            let symbol = crate::qualified::known_symbol(name);
            let (package, short) = crate::qualified::split_qualified(symbol)?;
            self.packages
                .iter()
                .any(|open| open == package.as_str())
                .then(|| find(short.as_str()))?
        })
    }

    // Cost: O(1) expected.
    fn declare(&mut self, name: String, what: Declared) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name, what);
        }
    }

    /// The value of `expr`, when the text shows it.
    // ast-walkers: allow -- reads one value, through its parentheses only
    // Cost: O(d + s), d = open scopes, s = size of `expr`.
    fn known(&self, expr: &Expr) -> Option<Known> {
        match expr {
            Expr::ArrayLiteral(items) => items
                .iter()
                .map(|item| match item {
                    Expr::Literal(literal) => Some(literal.clone()),
                    _ => None,
                })
                .collect::<Option<Vec<_>>>()
                .map(Known::List),
            Expr::BareWord(name) => match self.lookup(name) {
                Some(Declared::Constant(known)) => Some(known.clone()),
                Some(_) => None,
                None if name == "Nil" => Some(Known::Literal(Literal::NIL)),
                None => crate::ast::core_named_type::is_core_type_name(name)
                    .then(|| Known::Type(name.clone())),
            },
            Expr::Var(name) => match self.lookup(&format!("${name}")) {
                Some(Declared::Constant(known)) => Some(known.clone()),
                _ => None,
            },
            Expr::Grouped(inner) => self.known(inner),
            Expr::Literal(literal) => Some(Known::Literal(literal.clone())),
            _ => None,
        }
    }

    /// The class that decides whether a value fits `constraint`, by name, and
    /// whether the unit declares it. `None` when the text does not tell.
    // Cost: O(c * d), c = length of the subset chain, d = open scopes.
    fn nominal(&self, constraint: &str) -> Option<(String, bool)> {
        let mut name = constraint.to_string();
        // A chain longer than this is a cycle.
        for _ in 0..20 {
            let bare = crate::runtime::types::strip_type_smiley(&name).0.to_string();
            match self.lookup(&bare) {
                Some(Declared::Subset(base)) => name = base.clone(),
                Some(Declared::Type) => return Some((bare, true)),
                Some(_) => return None,
                None => {
                    let core = match (bare.as_str(), crate::runtime::native_types::native_family(&bare)) {
                        ("UInt", _) | (_, Some("int" | "uint")) => "Int",
                        (_, Some("num")) => "Num",
                        (_, Some("str")) => "Str",
                        (other, _) => other,
                    };
                    let judged = crate::ast::core_named_type::is_core_type_name(core)
                        && builtin_type_mro_strs(core).is_some()
                        && !crate::compile_shared::is_builtin_role_name(core);
                    return judged.then(|| (core.to_string(), false));
                }
            }
        }
        None
    }

    /// The error of `pd`'s default, if no call could bind it.
    // Cost: as `known` and `nominal`.
    fn refusal(&self, pd: &ParamDef) -> Option<RuntimeError> {
        let constraint = pd.type_constraint.as_deref()?;
        // The type of an `@`, `%` or `&` parameter speaks of what it holds.
        if pd.name.starts_with(['@', '%', '&']) || constraint.contains(['(', '[']) {
            return None;
        }
        let known = self.known(pd.default.as_ref()?)?;
        let (expected, own) = self.nominal(constraint)?;
        let got = known.type_name()?;
        // A type the catalog has no row for has no known ancestry.
        if got != "Nil" && builtin_type_mro_strs(got).is_none() {
            return None;
        }
        let fits = match got {
            "Nil" => matches!(expected.as_str(), "Mu" | "Any" | "Cool" | "Nil"),
            _ if own => false,
            _ => got == expected || builtin_type_is_a(got, &expected),
        };
        if fits {
            return None;
        }
        // A lexical type's name in the message is the one the program wrote.
        let expected = expected.split_once('\0').map_or(expected.as_str(), |(name, _)| name);
        let (value, shown) = known.shown();
        let mut attrs = ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Default value '{shown}' will never bind to a parameter of type {expected}"
            )),
        );
        attrs.insert("got".to_string(), value);
        attrs.insert(
            "expected".to_string(),
            crate::value::expected_type_object(expected),
        );
        attrs.insert("what".to_string(), Value::str_from("parameter"));
        let mut error = RuntimeError::typed("X::Parameter::Default::TypeCheck", attrs);
        error.set_code(Some(RuntimeErrorCode::ParseGeneric));
        error.set_line(usize::try_from(self.line).ok().filter(|&line| line > 0));
        Some(error)
    }

    /// Records what `stmt` declares, for the parameters after it.
    // Cost: O(s), s = size of a constant's value.
    fn note_declaration(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::SubsetDecl { name, base, .. } => {
                self.declare(name.resolve(), Declared::Subset(base.clone()));
            }
            Stmt::ClassDecl { name, .. } => self.declare(name.resolve(), Declared::Type),
            Stmt::EnumDecl { name, variants, .. } => {
                self.declare(name.resolve(), Declared::Type);
                for key in crate::parser::enum_value_names(variants) {
                    self.declare(key, Declared::Other);
                }
            }
            Stmt::RoleDecl { name, .. } | Stmt::Package { name, .. } => {
                self.declare(name.resolve(), Declared::Other);
            }
            Stmt::VarDecl {
                name,
                constant,
                expr,
                type_constraint,
                ..
            } => {
                let known = (constant.is_some() && type_constraint.is_none())
                    .then(|| self.known(expr))
                    .flatten();
                let name = name.trim_start_matches('\\').to_string();
                self.declare(name, known.map_or(Declared::Other, Declared::Constant));
            }
            _ => {}
        }
    }
}

impl<'ast> Visit<'ast> for StaticDefaults {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        self.scopes.push(HashMap::new());
        walk_stmts(self, body);
        self.scopes.pop();
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SetLine(line, _) => self.line = *line,
            // A parser desugaring is no lexical scope.
            crate::ast::sequence!(body) => return walk_stmts(self, body),
            _ => {}
        }
        // A type is in scope in its own body.
        self.note_declaration(stmt);
        let package = match stmt {
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::Package { name, .. } => Some(name.resolve()),
            _ => None,
        };
        if let Some(name) = package {
            let path = match self.packages.last() {
                Some(outer) => crate::qualified::qualified_text(outer, &name).as_str().to_string(),
                None => name,
            };
            self.packages.push(path);
            walk_stmt(self, stmt);
            self.packages.pop();
        } else {
            walk_stmt(self, stmt);
        }
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        if let Some(capture) = &param.type_capture {
            self.declare(capture.clone(), Declared::Other);
        }
        if self.found.is_none() {
            self.found = self.refusal(param);
        }
        walk_param(self, param);
    }
}
