//! Compiling a [`Stmt::PackageRuntimeBody`]: the run-time part of a class or
//! package body whose declaration the BEGIN prologue moved ahead (ADR-0134
//! §7, #10332).

use super::*;
use crate::ast::PackageRuntimeDecl;

/// The env name of `$?CLASS`, which the run-time part of a class body binds
/// to the class (see `Interpreter::bind_package_body_lexicals`).
pub const CLASS_LEXICAL: &str = "?CLASS";

impl Compiler {
    /// Re-enter the declared package and run its body's run-time statements.
    /// This is the same `PackageScope` a `package Foo { ... }` body runs in:
    /// the package is current, so the body's lexicals resolve through the
    /// package's static store as they do from its methods and subs.
    pub(super) fn compile_package_runtime_body(
        &mut self,
        name: Symbol,
        body: &[Stmt],
        lexicals: &[String],
        our_names: &[String],
        decl: PackageRuntimeDecl,
    ) {
        // A package body takes no signature: a placeholder directly in it is
        // `X::Placeholder::Block`, as for a body that was not split.
        if self.emit_block_placeholder_die(body) {
            return;
        }
        let qualified_name = match decl {
            PackageRuntimeDecl::Class {
                is_lexical,
                decl_id,
            } => self.qualified_class_decl_name(&name.resolve(), is_lexical, decl_id),
            PackageRuntimeDecl::Package => self.qualify_package_name(&name.resolve()),
        };
        let name_idx = self.code.add_constant(Value::str(qualified_name.clone()));
        // `$?CLASS` is a lexical of a class body too.
        let mut bound: Vec<&str> = lexicals.iter().map(String::as_str).collect();
        if matches!(decl, PackageRuntimeDecl::Class { .. }) {
            bound.push(CLASS_LEXICAL);
        }
        let lexicals_idx = if bound.is_empty() {
            crate::opcode::NO_PACKAGE_LEXICALS
        } else {
            self.code.add_constant(Value::str(bound.join("\n")))
        };
        let pkg_idx = self.code.emit(OpCode::PackageScope {
            name_idx,
            body_end: 0,
            lexicals_idx,
            decls_idx: u32::MAX,
            own_slots_idx: u32::MAX,
            slots_idx: u32::MAX,
        });
        let locals_from = self.code.locals.len();
        let saved_package = std::mem::replace(&mut self.current_package, qualified_name);
        let saved_in_unit = std::mem::replace(&mut self.in_unit_package, false);
        let saved_package_kind = self.current_package_kind.take();
        // `$?PACKAGE` in the body is the body's package, also inside a
        // routine whose own enclosing package is set (#18480).
        let saved_enclosing = self.enclosing_package.take();
        let saved_our_names =
            self.enter_eval_package_ours(body, our_names.iter().cloned().collect());
        let saved_lexicals = std::mem::replace(
            &mut self.package_body_lexicals,
            lexicals.iter().cloned().collect(),
        );
        // The body's own lexicals shadow a same-named outer lexical: hide the
        // outer one's slot while the body compiles.
        let shadowed: Vec<(String, u32)> = lexicals
            .iter()
            .chain(our_names)
            .filter_map(|name| self.local_map.remove_entry(name))
            .collect();
        // A `my &k` the body declares is an assignable Callable container for
        // the body's own statements too (`&k = sub { ... }`), not a
        // routine-name assignment, though its slot is hidden just above. Its
        // declaration may have been compiled ahead of `body` (the prologue),
        // so the name comes from `lexicals`, which carries the body's code
        // variables ([`Compiler::package_body_runtime_lexical_names`]).
        let saved_static_code_vars = self.class_body_static_code_vars.clone();
        self.class_body_static_code_vars.extend(
            lexicals
                .iter()
                .filter(|name| name.starts_with('&'))
                .cloned(),
        );
        let slots_opened = self.open_split_body_slots(body, lexicals);
        let has_handler = Self::has_catch_or_control(body);
        let outer_level = self.enter_package_body_level(body, has_handler);
        let saved_split = std::mem::replace(&mut self.package_body_split, true);
        if has_handler {
            // A body `CATCH`/`CONTROL` handles the body's own exceptions, as
            // a block's does (#22352).
            self.compile_implicit_try_sunk(body);
            self.code.emit(OpCode::Pop);
        } else {
            for s in body {
                self.compile_stmt_discarding_value(s);
            }
        }
        self.package_body_level = outer_level;
        self.package_body_split = saved_split;
        if slots_opened {
            self.pop_local_scope();
        }
        self.class_body_static_code_vars = saved_static_code_vars;
        self.local_map.extend(shadowed);
        let declared: Vec<&str> = crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl { name, .. } => Some(name.as_str()),
                _ => None,
            })
            .collect();
        self.set_package_scope_own_slots(pkg_idx, locals_from, declared);
        self.package_body_lexicals = saved_lexicals;
        self.package_runtime_our_names = saved_our_names;
        self.current_package = saved_package;
        self.enclosing_package = saved_enclosing;
        self.in_unit_package = saved_in_unit;
        self.current_package_kind = saved_package_kind;
        self.code.patch_body_end(pkg_idx);
    }

    /// [`Self::enter_eval_package_ours`] for a package block compiled whole.
    // Cost: O(n), n = the body's top-level statements.
    pub(super) fn enter_eval_package_our_names(
        &mut self,
        body: &[Stmt],
    ) -> Option<HashSet<String>> {
        self.enter_eval_package_ours(body, Self::package_body_our_names(body))
    }

    /// Enter a package body that declares `ours`, returning the enclosing
    /// body's names to put back. In an EVAL'd unit a bare variable the body
    /// does not declare is the caller's lexical (the unit has no slot for
    /// it), so `qualify_variable_name` has to keep it bare. An `our` in a
    /// nested block declares a variable of the package too.
    // Cost: O(n) in an EVAL'd unit, n = size of `body`; O(1) elsewhere.
    fn enter_eval_package_ours(
        &mut self,
        body: &[Stmt],
        mut ours: HashSet<String>,
    ) -> Option<HashSet<String>> {
        if self.in_eval_unit && !self.eval_unit_lax {
            super::body_scans::collect_nested_our_names(body, &mut ours);
            self.package_runtime_our_names.replace(ours)
        } else {
            self.package_runtime_our_names.take()
        }
    }

    /// Tell an EVAL'd unit which bare names are package variables: the `our`
    /// names of its own `body` and `outer_ours`, those the package around the
    /// `EVAL` has declared so far. Every other variable the unit does not
    /// declare is the caller's lexical, in the package around the `EVAL` and
    /// after the unit's own `unit package P;` alike, so
    /// `qualify_variable_name` keeps it bare.
    // Cost: O(n), n = size of `body`.
    pub fn seed_eval_unit_package_ours(&mut self, body: &[Stmt], mut outer_ours: HashSet<String>) {
        if !self.eval_unit_lax {
            super::body_scans::collect_nested_our_names(body, &mut outer_ours);
            self.package_runtime_our_names = Some(outer_ours);
        }
    }

    /// Record on the `PackageScope` at `pkg_idx` the local slots its body
    /// binds itself (`own_slots_idx`): every slot allocated since
    /// `locals_from`, and every slot named by one of `declared`, the names the
    /// body's own scope declares (a body `my`/`our` reuses a same-named outer
    /// slot). Its exit restores at least these (#9171).
    // Cost: O(r + d * L), r = slots allocated by the body, d = declared names,
    // L = locals. Once per compiled package body.
    pub(super) fn set_package_scope_own_slots<'a>(
        &mut self,
        pkg_idx: usize,
        locals_from: usize,
        declared: impl IntoIterator<Item = &'a str>,
    ) {
        let mut own: Vec<usize> = (locals_from..self.code.locals.len()).collect();
        for name in declared {
            own.extend(
                self.code.locals[..locals_from]
                    .iter()
                    .enumerate()
                    .filter(|(_, local)| local.as_str() == name)
                    .map(|(slot, _)| slot),
            );
        }
        if own.is_empty() {
            return;
        }
        let idx = self.code.add_constant(Value::array(
            own.into_iter()
                .map(|slot| Value::int(slot as i64))
                .collect::<Vec<_>>(),
        ));
        if let OpCode::PackageScope { own_slots_idx, .. } = &mut self.code.ops[pkg_idx] {
            *own_slots_idx = idx;
        }
    }

    /// The `my` lexicals a class or package body declares at its top level,
    /// for [`Compiler::package_body_lexicals`].
    pub fn package_body_lexical_names(body: &[Stmt]) -> HashSet<String> {
        let mut names = HashSet::new();
        for stmt in crate::ast::scope_members(body) {
            match stmt {
                Stmt::VarDecl {
                    name,
                    is_our: false,
                    is_dynamic: false,
                    custom_traits,
                    constant,
                    ..
                } if !name.starts_with('&') && !constant.is_some() => {
                    names.insert(name.clone());
                }
                _ => {}
            }
        }
        names
    }

    /// The names a package body declares `our` at its own top level, which
    /// stay package variables there even when an enclosing lexical of the
    /// same name is in scope.
    // Cost: O(n), n = the body's top-level statements.
    pub fn package_body_our_names(body: &[Stmt]) -> HashSet<String> {
        crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name, is_our: true, ..
                } => Some(name.clone()),
                _ => None,
            })
            .collect()
    }

    /// The lexicals the run-time part of a split package body shares with its
    /// declaration through the package's static store: the `my` lexicals of
    /// [`Compiler::package_body_lexical_names`] plus its `my &code` variables,
    /// which a method of the type calls by bare name.
    // Cost: O(n), n = the body's top-level statements.
    pub fn package_body_runtime_lexical_names(body: &[Stmt]) -> HashSet<String> {
        let mut names = Self::package_body_lexical_names(body);
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl {
                name,
                is_our: false,
                is_dynamic: false,
                ..
            } = stmt
                && name.starts_with('&')
            {
                names.insert(name.clone());
            }
        }
        names
    }
}
