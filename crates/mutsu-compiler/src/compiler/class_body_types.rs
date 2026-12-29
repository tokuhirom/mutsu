//! The types a class or role body declares, as the code of the body names them
//! (#24295).
//!
//! No scope frame lists them: each statement of a class body is its own chunk,
//! and its methods are compiled apart. A bare `In` in a method of
//! `class H { my class In { } }` is that class though, also where the code
//! around `H` declares an `In` of its own.

use super::Compiler;
use crate::ast::Stmt;
use std::collections::HashMap;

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
        let mut types = ClassBodyTypes::new();
        let frames_around = self.enclosing_scopes.len() + self.local_scopes.len();
        for stmt in crate::ast::scope_members(body) {
            if let Some((spelled, registered, decl_id)) = declared(stmt, package) {
                if let Stmt::EnumDecl { variants, .. } = stmt
                    && let Some(registered) = &registered
                {
                    for (key, _) in variants {
                        // A key of two enums of the body is neither's: its
                        // entry has the last one's plain name.
                        types
                            .entry(enum_key_entry(key))
                            .and_modify(|shared| shared.registered = Some(spelled.clone()))
                            .or_insert_with(|| ClassBodyType {
                                registered: Some(format!("{registered}::{key}")),
                                decl_id,
                                frames_around,
                            });
                    }
                }
                // A stub and its completion share the stub's registration.
                types.entry(spelled).or_insert_with(|| ClassBodyType {
                    registered,
                    decl_id,
                    frames_around,
                });
            }
        }
        for (spelled, outer) in &self.class_body_types {
            types
                .entry(spelled.clone())
                .or_insert_with(|| outer.clone());
        }
        let saved = std::mem::replace(&mut self.class_body_types, types);
        let result = f(self);
        self.class_body_types = saved;
        result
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

    /// The full name (`E::a`, or `E\0<id>::a` for a `my enum`) of the enum key
    /// of a scope around this frame that the bare word `name` names here;
    /// `None` for any other word, and where the enum's registered name is not known.
    // Cost: O(s), s = scope frames.
    pub(super) fn written_enum_key(&self, name: &str) -> Option<String> {
        // A key this frame declares is bound in it when the word is read.
        self.enum_key_around(name, &[])
    }

    /// [`Self::written_enum_key`] for the signature of a routine that this
    /// frame declares: a key of the frame is around it, too.
    // Cost: O(s), s = scope frames.
    pub(super) fn param_enum_key(&self, name: &str) -> Option<String> {
        self.enum_key_around(name, &self.local_scopes)
    }

    /// The full name of the enum key `name` of the scopes `own` of this frame,
    /// or of the scopes around it. A scope of the frame that is not among
    /// `own` and declares `name` answers `None`.
    // Cost: O(s), s = scope frames.
    fn enum_key_around(
        &self,
        name: &str,
        own: &[std::rc::Rc<super::lex_scope::ScopeFrame>],
    ) -> Option<String> {
        if self.in_role_body || crate::qualified::is_qualified_str(name) {
            return None;
        }
        let (term, routine) = (crate::term_names::term_key(name), format!("&{name}"));
        let hides = |frame: &super::lex_scope::ScopeFrame| {
            frame.names_type(name) || frame.contains_key(&term) || frame.contains_key(&routine)
        };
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
            // are nearer than the body.
            let outer = if around.len() + self.enclosing_scopes.len() < declared.frames_around {
                0
            } else {
                declared.frames_around
            };
            let nearer = around
                .iter()
                .chain(self.enclosing_scopes.iter())
                .chain(self.local_scopes.iter())
                .skip(outer)
                .any(|frame| frame.enum_key(name).is_some() || hides(frame));
            if !nearer {
                return declared
                    .registered
                    .clone()
                    .filter(|full| crate::qualified::is_qualified_str(full));
            }
        }
        if own.is_empty()
            && self
                .local_scopes
                .iter()
                .any(|frame| frame.enum_key(name).is_some() || hides(frame))
        {
            return None;
        }
        for frame in own
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
        {
            if let Some(full) = frame.enum_key(name) {
                // No enum's for a key that two enums of the scope share.
                let (ty, key) = full.rsplit_once("::")?;
                let registered = frame.type_in_scope(ty).flatten()?;
                return Some(format!("{registered}::{key}"));
            }
            if hides(frame) {
                return None;
            }
        }
        None
    }
}
