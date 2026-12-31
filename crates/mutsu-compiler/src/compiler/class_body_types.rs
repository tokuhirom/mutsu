//! The types a class or role body declares, as the code of the body names them
//! (#24295).
//!
//! No scope frame lists them: each statement of a class body is its own chunk,
//! and its methods are compiled apart. A bare `In` in a method of
//! `class H { my class In { } }` is that class though, also where the code
//! around `H` declares an `In` of its own.

use super::Compiler;
use crate::ast::Stmt;
use crate::symbol::Symbol;
use std::collections::HashMap;
use std::rc::Rc;

/// A type one of the class bodies around the code declares.
#[derive(Clone)]
pub(super) struct ClassBodyType {
    /// The name the registry holds it under, where that is known.
    registered: Option<String>,
    /// The id of its first declaration in the body, 0 for a type of the
    /// body's package.
    decl_id: u64,
    /// How many scope frames are around the class. A frame further in is
    /// nearer to the code than the class body is.
    frames_around: usize,
    /// Whether it is a class or a package, whose `our` symbols are members of
    /// it (`$In::x`). An enum's keys are looked up on their own.
    holds_symbols: bool,
    /// Where the statement that declares it starts in the source, when known.
    declared_at: Option<u32>,
    /// What its bodies declare as `our`, a routine without `&`, and whether
    /// that is a routine.
    members: Rc<HashMap<String, bool>>,
}

impl ClassBodyType {
    /// An entry that only marks a name, or stands for an enum key.
    // Cost: O(1).
    fn mark(registered: Option<String>, decl_id: u64) -> Self {
        Self {
            registered,
            decl_id,
            frames_around: 0,
            holds_symbols: false,
            declared_at: None,
            members: Rc::default(),
        }
    }
}

/// What the class or package `decl` declares as `our` in its body: the names
/// that `P::name` finds in it, each with whether it is a routine, which is
/// listed without its `&`.
// Cost: O(n), n = statements reachable through plain block nesting and keys of
// the body's enums.
fn members_of(decl: &Stmt) -> HashMap<String, bool> {
    let (Stmt::ClassDecl { body, .. } | Stmt::Package { body, .. }) = decl else {
        return HashMap::new();
    };
    let mut members = HashMap::new();
    let nested = super::body_scans::nested_our_subs(body);
    for stmt in crate::ast::scope_members(body).chain(nested) {
        match stmt {
            Stmt::SubDecl {
                name,
                scope: crate::ast::SubScope::Our,
                ..
            }
            | Stmt::ProtoDecl {
                name, is_our: true, ..
            }
            | Stmt::MethodDecl {
                name, is_our: true, ..
            }
            | Stmt::ClassDecl {
                name,
                is_lexical: false,
                ..
            }
            | Stmt::RoleDecl {
                name,
                is_lexical: false,
                ..
            }
            | Stmt::SubsetDecl {
                name, is_my: false, ..
            }
            | Stmt::Package {
                name, is_my: false, ..
            } => {
                let name = name.resolve();
                let name = name.split("::").next().unwrap_or_default().to_string();
                let is_routine = matches!(
                    stmt,
                    Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. } | Stmt::MethodDecl { .. }
                );
                *members.entry(name).or_default() |= is_routine;
            }
            Stmt::EnumDecl {
                name,
                is_my: false,
                variants,
                ..
            } => {
                members.entry(name.resolve().to_string()).or_default();
                for (key, _) in variants {
                    members.entry(key.clone()).or_default();
                }
            }
            Stmt::VarDecl {
                name, is_our: true, ..
            } => {
                let name = crate::term_names::term_spelling(name).unwrap_or(name);
                members
                    .entry(name.strip_prefix('&').unwrap_or(name).to_string())
                    .or_default();
            }
            _ => {}
        }
    }
    members
}

/// How the code spells a qualified name.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Written {
    /// `$P::q`, `@P::q`, `%P::q`.
    Variable,
    /// `&P::q`.
    Code,
    /// `P::q`, `P::q()`.
    Term,
}

/// By spelling, the types of the class bodies around the code. The nearest
/// body's wins.
pub(super) type ClassBodyTypes = HashMap<String, ClassBodyType>;

/// The spelling of the type `stmt` declares, the name it is registered under
/// in a class or role stored as `package`, where that is known here, and the
/// id in that name (0: none).
// Cost: O(n), n = length of the names.
fn declared(stmt: &Stmt, package: Option<&str>) -> Option<(String, Option<String>, u64)> {
    let (name, lexical_id) = match stmt {
        Stmt::ClassDecl {
            name,
            is_lexical,
            decl_id,
            ..
        }
        | Stmt::RoleDecl {
            name,
            is_lexical,
            decl_id,
            ..
        } => (name, is_lexical.then_some(*decl_id)),
        Stmt::SubsetDecl {
            name,
            is_my,
            decl_id,
            ..
        } => (name, is_my.then_some(*decl_id)),
        Stmt::EnumDecl {
            name,
            is_my,
            decl_id,
            ..
        } => (name, is_my.then_some(*decl_id)),
        // A `my package` is stored by its own id, which the scopes tell.
        Stmt::Package {
            name, is_my: false, ..
        } => (name, None),
        _ => return None,
    };
    let spelled = name.resolve();
    if spelled.is_empty()
        || crate::qualified::is_qualified_str(&spelled)
        || spelled.starts_with("__")
    {
        return None;
    }
    let decl_id = lexical_id.unwrap_or_default();
    let package = match stmt {
        // A `my subset` is stored under the source name of its owner.
        Stmt::SubsetDecl { is_my: true, .. } => {
            package.map(|package| package.split('\u{0}').next().unwrap_or_default())
        }
        // An enum of a lexical class is reached through the class.
        Stmt::EnumDecl { .. } => package.filter(|package| !package.contains('\u{0}')),
        _ => package,
    };
    let registered = package.map(|package| match decl_id {
        0 => format!("{package}::{spelled}"),
        id => format!("{package}::{spelled}\u{0}{id}"),
    });
    Some((spelled, registered, decl_id))
}

/// The entry of [`ClassBodyTypes`] for the enum key `key`, whose `registered`
/// is the full name (`C::E\0<id>::a`): no type is spelled so.
// Cost: O(|key|).
pub(super) fn enum_key_entry(key: &str) -> String {
    format!("\u{0}{key}")
}

/// The entry of [`ClassBodyTypes`] that says that the body declares a type by
/// the name `R::A`: [`Compiler::class_body_symbol`] tells whether that is a
/// member of the body's own `R`.
// Cost: O(|name|).
fn qualified_entry(name: &str) -> String {
    format!("\u{0}\u{0}{name}")
}

/// The name with `::` that `stmt` declares a type by, and whether it is a `my`
/// type. An `our` type of such a name is a member of the class: `C::R::A`.
// Cost: O(n), n = length of the name.
fn declared_by_qualified_name(stmt: &Stmt) -> Option<(String, bool)> {
    let (Stmt::ClassDecl {
        name,
        is_lexical: is_my,
        ..
    }
    | Stmt::RoleDecl {
        name,
        is_lexical: is_my,
        ..
    }
    | Stmt::SubsetDecl { name, is_my, .. }
    | Stmt::EnumDecl { name, is_my, .. }
    | Stmt::Package { name, is_my, .. }) = stmt
    else {
        return None;
    };
    let name = name.resolve();
    crate::qualified::is_qualified_str(&name).then(|| (name.to_string(), *is_my))
}

/// The types that the class or role body `body`, stored as `package`, declares
/// at its own level. [`Compiler::enter_types_of_body`] places them.
// Cost: O(n), n = statements at the body's own level and keys of its enums.
pub(super) fn types_of_body(body: &[Stmt], package: Option<&str>) -> ClassBodyTypes {
    let mut types = ClassBodyTypes::new();
    let mut declared_at = None;
    for stmt in crate::ast::scope_members(body) {
        if let Stmt::SetLine(_, span) = stmt {
            declared_at = (*span != crate::ast::SrcSpan::NONE).then_some(span.from);
            continue;
        }
        if let Some((name, is_my)) = declared_by_qualified_name(stmt) {
            // Of an `our` and a `my` one, the entry is the `my` one's.
            types
                .entry(qualified_entry(&name))
                .and_modify(|entry| entry.decl_id |= u64::from(is_my))
                .or_insert_with(|| ClassBodyType::mark(None, u64::from(is_my)));
            continue;
        }
        if let Stmt::EnumDecl { name, variants, .. } = stmt
            && name.as_str().is_empty()
        {
            // The keys of a nameless enum are bound in the body; the compiler
            // does not know the full names.
            for (key, _) in variants {
                types
                    .entry(enum_key_entry(key))
                    .or_insert_with(|| ClassBodyType::mark(None, 0));
            }
            continue;
        }
        let Some((spelled, registered, decl_id)) = declared(stmt, package) else {
            continue;
        };
        if let Stmt::EnumDecl { variants, .. } = stmt
            && let Some(registered) = &registered
        {
            for (key, _) in variants {
                // A key of two enums of the body is neither's: its entry has
                // the last one's plain name.
                types
                    .entry(enum_key_entry(key))
                    .and_modify(|shared| shared.registered = Some(spelled.clone()))
                    .or_insert_with(|| {
                        ClassBodyType::mark(Some(format!("{registered}::{key}")), decl_id)
                    });
            }
        }
        // A stub and its completion share the stub's registration.
        let members = members_of(stmt);
        types
            .entry(spelled)
            .and_modify(|stub| Rc::make_mut(&mut stub.members).extend(members.clone()))
            .or_insert_with(|| ClassBodyType {
                registered,
                decl_id,
                frames_around: 0,
                holds_symbols: matches!(stmt, Stmt::ClassDecl { .. } | Stmt::Package { .. }),
                declared_at,
                members: Rc::new(members),
            });
    }
    types
}

impl Compiler {
    /// Compile parts of the body of a class or role stored as `package`
    /// (`None` where that is not known) with `f`, the types it declares known.
    // Cost: O(n + o), n = statements at the body's own level, o = types of the
    // bodies further out, plus `f`.
    pub(super) fn within_body_types<R>(
        &mut self,
        body: &[Stmt],
        package: Option<&str>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let mut types = types_of_body(body, package);
        if self.in_role_body {
            // A method of a role does not find the key of a nameless enum of
            // the role by its bare name: only the named ones count.
            types.retain(|name, entry| {
                entry.registered.is_some()
                    || !name.starts_with('\u{0}')
                    || name.starts_with(&qualified_entry(""))
            });
        }
        let saved = self.enter_types_of_body(types);
        let result = f(self);
        self.class_body_types = saved;
        result
    }

    /// Whether a name in the code here may mean a member of a type that a class
    /// or role body around it declares.
    // Cost: O(t), t = types of the bodies.
    pub(super) fn body_types_hold_symbols(&self) -> bool {
        self.class_body_types.values().any(|ty| ty.holds_symbols)
    }

    /// Make `types`, those of a body written inside the scopes open now, known.
    /// Returns the ones known before, for the caller to put back.
    // Cost: O(t + o), t = `types`, o = types of the bodies further out.
    pub(super) fn enter_types_of_body(&mut self, mut types: ClassBodyTypes) -> ClassBodyTypes {
        let frames_around = self.enclosing_scopes.len() + self.local_scopes.len();
        for declared in types.values_mut() {
            declared.frames_around = frames_around;
        }
        for (spelled, outer) in &self.class_body_types {
            types
                .entry(spelled.clone())
                .or_insert_with(|| outer.clone());
        }
        std::mem::replace(&mut self.class_body_types, types)
    }

    /// Take `span` for the place of the member of a class body compiled next.
    // Cost: O(1).
    pub(super) fn note_member_statement(&self, span: crate::ast::SrcSpan) {
        self.member_stmt_from
            .set((span != crate::ast::SrcSpan::NONE).then_some(span.from));
    }

    /// The id of the first declaration of the type `name` in the class or role
    /// body whose statement is being compiled at the body's own level (0: the
    /// type is the package's).
    // Cost: O(l), l = length of the name.
    pub(super) fn first_decl_in_this_body(&self, name: &str) -> Option<u64> {
        let declared = self.class_body_types.get(name)?;
        // A statement of the body is compiled in a chunk of its own.
        let scopes_around = self
            .enclosing_scopes
            .len()
            .saturating_sub(usize::from(self.runs_in_type_body));
        let at_body_level = scopes_around <= declared.frames_around
            && self.local_scopes.len() <= 1
            && !self.in_closure_body
            && !self.lexically_in_routine
            && !self.lexically_in_method;
        at_body_level.then_some(declared.decl_id)
    }

    /// The type a class body around this code declares as `name`, when no scope
    /// nearer to the code declares that spelling: its registered name, or
    /// `Some(None)` where that is not known here.
    // Cost: O(s), s = scope frames.
    pub(super) fn class_body_type(&self, name: &str) -> Option<Option<&str>> {
        let declared = self.class_body_types.get(name)?;
        // Code compiled apart from the scopes around it cannot tell.
        if self.enclosing_scopes.len() < declared.frames_around {
            return Some(None);
        }
        if self.type_capture_locals.contains(name)
            || self.enclosing_type_captures.contains(name)
            || self.sigilless_locals.contains(name)
        {
            return None;
        }
        let term = crate::term_names::term_key(name);
        let nearer = self
            .enclosing_scopes
            .iter()
            .chain(self.local_scopes.iter())
            .skip(declared.frames_around)
            .any(|frame| frame.names_type(name) || frame.contains_key(&term));
        (!nearer).then_some(declared.registered.as_deref())
    }

    /// The full name of `P::q` (with or without a sigil) for a class or
    /// package `P` that a class body around this code declares: `C::P::q`.
    /// `None` for any other name and where the full name of `P` is not known
    /// here.
    ///
    /// Anything but a variable has to be something that the
    /// body of `P` declares: any other is looked up by the name as written,
    /// which also finds a type declared as `P::q` and a member of an outer
    /// `P`. Code before the declaration of `P` means an outer `P`, except where
    /// it calls a routine (`P::f()`), whose name is looked up when it runs.
    // Cost: O(n * p + s), n = length of the name, p = its parts, s = scope
    // frames.
    pub(super) fn class_body_symbol(&self, name: &str, form: Written) -> Option<String> {
        if self.class_body_types.is_empty() {
            return None;
        }
        let head = super::written_packages::qualifier_head(name)?;
        let declared = self.class_body_types.get(head)?;
        if !declared.holds_symbols {
            return None;
        }
        let is_call = if form == Written::Variable {
            false
        } else {
            let start = name.find(head)? + head.len() + 2;
            let member = name[start..].split("::").next()?;
            let is_routine = *declared.members.get(member)?;
            is_routine && form == Written::Term
        };
        let before = self.last_stmt_from.zip(declared.declared_at);
        if !is_call && before.is_some_and(|(here, there)| here < there) {
            return None;
        }
        let head_is_my = declared.decl_id != 0;
        let full = self.class_body_type(head)??;
        let start = name.find(head)?;
        let written = &name[start..];
        let own_declaration = written
            .match_indices("::")
            .skip(1)
            .map(|(end, _)| &written[..end])
            .chain([written])
            .filter_map(|prefix| self.class_body_types.get(&qualified_entry(prefix)))
            // `class P::q` beside a `my class P` is no member of that one.
            .any(|entry| entry.decl_id != 0 || head_is_my || form != Written::Variable);
        if own_declaration {
            return None;
        }
        Some([&name[..start], full, &name[start + head.len()..]].concat())
    }

    /// The type whose own stash `P::` names, when a class body around this
    /// code declares `P` and only the binding the code sees tells its full
    /// name (an enum of a `my class`).
    // Cost: O(n + s), n = length of the name, s = scope frames.
    pub(super) fn class_body_stash_type<'a>(&self, stash: &'a str) -> Option<&'a str> {
        let name = stash.strip_suffix("::")?;
        matches!(self.class_body_type(name), Some(None)).then_some(name)
    }

    /// Whether a class or role body around the code declares an enum with a
    /// name of its own that has the key `key`.
    // Cost: O(|key|).
    pub(super) fn class_body_names_enum_key(&self, key: &str) -> bool {
        self.class_body_types
            .get(&enum_key_entry(key))
            .is_some_and(|declared| declared.registered.is_some())
    }

    /// The exception for the bare word `name` when two enums of the class or
    /// role body around it have a key of that name.
    // Cost: O(s), s = scope frames.
    pub(super) fn shared_body_enum_key(&self, name: &str) -> Option<crate::value::RuntimeError> {
        let declared = self.class_body_types.get(&enum_key_entry(name))?;
        let last = declared.registered.as_deref()?;
        let nearer = self.local_scopes.iter().any(|frame| {
            frame.enum_key(name).is_some()
                || frame.names_type(name)
                || frame.contains_key(&crate::term_names::term_key(name))
                || frame.contains_key(&format!("&{name}"))
        });
        (!crate::qualified::is_qualified_str(last) && !nearer)
            .then(|| crate::value::RuntimeError::poisoned_enum_alias(name, last))
    }

    /// The full name of the enum key `name`, where the innermost scope that has
    /// anything of the name declares it further on.
    // Cost: O(s), s = scope frames.
    fn enum_key_further_on(&self, name: &str) -> Option<String> {
        let (term, routine) = (crate::term_names::term_key(name), format!("&{name}"));
        self.local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .find(|frame| {
                frame.enum_key(name).is_some()
                    || frame.names_type(name)
                    || frame.contains_key(&term)
                    || frame.contains_key(&routine)
            })
            .filter(|frame| frame.enum_key_ahead(name))
            .and_then(|frame| registered_enum_key(frame, name))
    }

    /// [`Self::written_enum_key`] of a key declared further on, where a scope
    /// around has a constant or a sigilless variable of the name.
    // Cost: O(1) for a name that is no such term, else O(s), s = scope frames.
    pub(super) fn enum_key_over_term(&self, name: &str) -> Option<String> {
        let over_term = self.names_sigilless_binding(name)
            || self.names_term_constant(name)
            || self.enclosing_term_constants.contains(name)
            || self.outer_constant_names.contains(name);
        if !over_term {
            return None;
        }
        self.enum_key_further_on(name)?;
        self.written_enum_key(name)
    }

    /// The constant of the bare word `name`, which names `registered` here. A
    /// key read ahead of its enum is noted for a compile of this code apart
    /// from the scopes around it (`CompiledCode::keys_read_ahead`), unless a
    /// scope of this chunk has the key that makes it one.
    // Cost: O(s + w), s = scope frames, w = such words of the chunk.
    pub(super) fn add_written_word(&mut self, name: &str, registered: &str) -> u32 {
        if self.enum_key_further_on(name).as_deref() == Some(registered)
            && !self
                .local_scopes
                .iter()
                .any(|frame| frame.enum_key(name).is_some() && !frame.enum_key_ahead(name))
        {
            let key = Symbol::intern(name);
            if !self.code.keys_read_ahead.contains(&key) {
                self.code.keys_read_ahead.push(key);
            }
        }
        self.code.add_written_type_word(name, registered)
    }

    /// The full name (`E::a`, or `E\0<id>::a` for a `my enum`) of the enum key
    /// that the bare word `name` names here: one of the scopes of this frame,
    /// or of a scope around it. `None` for any other word, and where the enum's
    /// registered name is not known.
    ///
    /// The frame's own scopes count because the body of a loop, an `if` or a
    /// `when` leaves its key bound in the env past its end (#25742). A key that
    /// such a scope declares further on is the word's only where the scopes
    /// around it have a key or a constant of the name, as in Rakudo: a routine
    /// or a type of the name is what the word means.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_enum_key(&self, name: &str) -> Option<String> {
        if self.in_role_body || crate::qualified::is_qualified_str(name) {
            return None;
        }
        let (term, routine) = (crate::term_names::term_key(name), format!("&{name}"));
        let hides = |frame: &super::lex_scope::ScopeFrame| {
            frame.names_type(name) || frame.contains_key(&term) || frame.contains_key(&routine)
        };
        let ahead = self.enum_key_further_on(name);
        if let Some(declared) = self.class_body_types.get(&enum_key_entry(name)) {
            // The chunk of an attribute's or a parameter's default has the
            // scopes around it apart.
            let apart = self.enclosing_scopes.len() < declared.frames_around;
            let around = if apart {
                self.declaring_scopes.as_slice()
            } else {
                &[]
            };
            // A method has none of the scopes around the type: all of its own
            // are nearer than the body. The body itself has them as its own.
            let outer = if self.lexically_in_method
                && around.len() + self.enclosing_scopes.len() < declared.frames_around
            {
                0
            } else {
                declared.frames_around
            };
            let nearer = around
                .iter()
                .chain(self.enclosing_scopes.iter())
                .chain(self.local_scopes.iter())
                .skip(outer)
                .any(|frame| {
                    let key = frame.enum_key(name).is_some();
                    (key && !frame.enum_key_ahead(name)) || hides(frame)
                });
            if !nearer {
                return ahead.or_else(|| {
                    let registered = declared.registered.clone();
                    registered.filter(|full| crate::qualified::is_qualified_str(full))
                });
            }
        }
        for frame in self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
            .filter(|frame| !frame.enum_key_ahead(name))
        {
            if frame.enum_key(name).is_some() {
                return ahead.or_else(|| registered_enum_key(frame, name));
            }
            if hides(frame) {
                // A routine or a type is what the word means already; a
                // constant is looked up by name, as a key is.
                return ahead.filter(|_| frame.contains_key(&term));
            }
        }
        None
    }
}

/// The full name of the key `name` that an enum of the scope `frame` declares.
/// `None` for a key that two enums of the scope share, and where the enum's
/// registered name is not known.
// Cost: O(|name|).
fn registered_enum_key(frame: &super::lex_scope::ScopeFrame, name: &str) -> Option<String> {
    let (ty, key) = frame.enum_key(name)?.rsplit_once("::")?;
    let registered = frame.type_in_scope(ty).flatten()?;
    Some(format!("{registered}::{key}"))
}
