//! Which free variables of a package's code are the `my` variables of a
//! package body further out.
//!
//! The run time keeps the variables of a package body under the package's name
//! and looks a routine's free variable up under the package the routine runs
//! in. In `module M { my $z; module N { sub f { $z } } }` that is `N`, and the
//! variable is `M`'s. Whether `N` is written inside `M`'s body, and whether a
//! nearer scope has the name too, only the compiler knows: it records the
//! variable's package in `CompiledCode::package_homes` (#25789).

use super::Compiler;
use super::decl_plan::PackageChunkLexicals;
use super::lex_scope::ScopeFrame;
use crate::ast::Stmt;
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

/// The variables of enclosing package bodies visible to some code, with the
/// package of each. The own package of the code is not listed.
pub(super) type PackageHomes = Option<Rc<HashMap<String, Symbol>>>;

/// The body of a package as a routine or a closure in it sees it: what a
/// package written in that code has around it.
pub(super) struct AroundBody {
    package: Symbol,
    /// The variables of a class body, which are in no frame.
    own: Rc<HashSet<String>>,
    /// The scopes open around the code from the body on; `true` for one of the
    /// body itself, else a nearer one.
    scopes: Vec<(bool, Rc<ScopeFrame>)>,
}

/// What entering a package body replaces, for its end.
pub(super) struct AroundPackageBody {
    homes: PackageHomes,
    own: Rc<HashSet<String>>,
    body_frame: Option<usize>,
    in_block: bool,
}

impl Compiler {
    /// The body of a package written here starts: `self.current_package` is
    /// still the package around it. Called ahead of the push of the body's
    /// scope frame.
    // Cost: O(d), d = variables the open scopes and the enclosing package
    // bodies declare.
    pub(super) fn enter_package_homes(&mut self) -> AroundPackageBody {
        let own = self.homes_with_own_package();
        let in_block = self.package_in_block || self.package_here_is_in_block();
        AroundPackageBody {
            in_block: std::mem::replace(&mut self.package_in_block, in_block),
            homes: std::mem::replace(&mut self.package_homes, own),
            own: std::mem::take(&mut self.package_own_lexicals),
            body_frame: self.package_body_frame.replace(self.local_scopes.len()),
        }
    }

    /// A declaration is compiled here, apart from the package bodies it is
    /// written in (`hoist_nested_types.rs`): `homes` are their variables.
    // Cost: O(1).
    pub(super) fn enter_shell_homes(
        &mut self,
        homes: HashMap<String, Symbol>,
    ) -> AroundPackageBody {
        AroundPackageBody {
            in_block: std::mem::replace(&mut self.package_in_block, true),
            homes: self.package_homes.replace(Rc::new(homes)),
            own: std::mem::take(&mut self.package_own_lexicals),
            body_frame: self.package_body_frame.replace(self.local_scopes.len()),
        }
    }

    // Cost: O(1).
    pub(super) fn leave_package_homes(&mut self, around: AroundPackageBody) {
        self.package_homes = around.homes;
        self.package_own_lexicals = around.own;
        self.package_body_frame = around.body_frame;
        self.package_in_block = around.in_block;
    }

    /// Whether the site is in a routine of the unit: the top level of an `EVAL`
    /// that a routine runs is none.
    // Cost: O(1).
    pub(super) fn declares_in_routine(&self) -> bool {
        (self.is_routine || self.lexically_in_routine) && !self.is_mainline && !self.in_eval_unit
    }

    /// Whether a package body that starts here stands in a block or a routine
    /// of the unit, or of the package around it.
    // Cost: O(s), s = the scopes open around the site.
    fn package_here_is_in_block(&self) -> bool {
        self.declares_in_routine()
            || self.lexically_in_block
            || match self.package_body_frame {
                Some(_) => self.in_block_of_package_body(),
                None => {
                    let open = self.local_scopes.iter().skip(self.unit_root_scope + 1);
                    open.into_iter().any(|frame| !frame.no_block)
                }
            }
    }

    /// `package_homes` for a package body that starts here: the variables of
    /// the current package's body join, and those that a scope in between
    /// declares again leave.
    // Cost: O(d), d as in `enter_package_homes`.
    pub(super) fn homes_with_own_package(&self) -> PackageHomes {
        let mut homes = self.package_homes.as_deref().cloned().unwrap_or_default();
        let package = Symbol::intern(&self.current_package);
        if let Some(around) = self.around_body.as_ref()
            && self.package_body_frame.is_none()
        {
            for name in around.own.iter() {
                homes.insert(name.clone(), around.package);
            }
            for (body, frame) in &around.scopes {
                for name in frame.all_declared_names() {
                    if *body {
                        homes.insert(name.clone(), around.package);
                    } else {
                        homes.remove(name);
                    }
                }
            }
        }
        // A class body's statement: the body's variables are in no frame.
        for name in self.package_own_lexicals.iter() {
            homes.insert(name.clone(), package);
        }
        // The scopes ahead of the current package's body are in the table.
        let body = self.package_body_frames();
        let from = body.as_ref().map_or(0, |body| body.start);
        for (at, frame) in self.local_scopes.iter().enumerate().skip(from) {
            for name in self.loop_params_around(at) {
                homes.remove(name);
            }
            for name in frame.all_declared_names() {
                if body.as_ref().is_some_and(|body| body.contains(&at)) {
                    homes.insert(name.clone(), package);
                } else {
                    homes.remove(name);
                }
            }
        }
        for name in self.loop_params_around(self.local_scopes.len()) {
            homes.remove(name);
        }
        (!homes.is_empty()).then(|| Rc::new(homes))
    }

    /// The parameters of the open `for` loops that stand right around the
    /// scope number `at`: they are in no frame. None of a loop around the
    /// package being compiled, whose table leaves them out.
    // Cost: O(l + p), l = open loops, p = the names returned.
    fn loop_params_around(&self, at: usize) -> impl Iterator<Item = &String> {
        let ours = self.package_body_frame.is_none_or(|body| at > body);
        let loops = self.for_param_scopes.iter().enumerate();
        loops
            .filter(move |(_, (depth, _))| ours && *depth == at)
            .flat_map(|(nth, (_, start))| {
                let next = self.for_param_scopes.get(nth + 1);
                let end = next.map_or(self.for_param_names.len(), |(_, start)| *start);
                self.for_param_names.get(*start..end).unwrap_or_default()
            })
    }

    /// Those of every open loop of the package being compiled.
    // Cost: O(l + p), as `loop_params_around`.
    fn loop_params_of_package(&self) -> impl Iterator<Item = &String> {
        self.loop_params_from(self.package_body_frame.map_or(0, |body| body + 1))
    }

    /// Those of every open loop that stands inside the scope number `scope - 1`.
    // Cost: O(l + p), as `loop_params_around`.
    pub(super) fn loop_params_from(&self, scope: usize) -> impl Iterator<Item = &String> {
        let mut loops = self.for_param_scopes.iter();
        let from = loops.find(|(depth, _)| *depth >= scope);
        let start = from.map_or(self.for_param_names.len(), |(_, start)| *start);
        self.for_param_names.iter().skip(start)
    }

    /// Hand `chunk`, the compiler of a part of the class or role body of
    /// `package`, whose own variables `body` lists, those of the bodies around
    /// it.
    // Cost: O(d), d as in `enter_package_homes`.
    pub(super) fn hand_homes_to_type_body(
        &self,
        chunk: &mut Compiler,
        package: &str,
        body: &PackageChunkLexicals,
    ) {
        chunk.package_own_lexicals = Rc::new(body.own.clone());
        if package != self.current_package {
            chunk.package_homes = self.homes_around_type_body(body);
        }
    }

    /// `package_homes` for the statements of a class or role body written
    /// here, whose own names `body` lists: they are nearer than any variable
    /// of a body around it.
    // Cost: O(d + b), d as in `enter_package_homes`, b = names of the body.
    pub(super) fn homes_around_type_body(&self, body: &PackageChunkLexicals) -> PackageHomes {
        let homes = self.homes_with_own_package()?;
        let mut own = body.own.iter().chain(&body.own_ours);
        if own.all(|name| !homes.contains_key(name)) {
            return Some(homes);
        }
        let mut left = Rc::unwrap_or_clone(homes);
        for name in body.own.iter().chain(&body.own_ours) {
            left.remove(name);
        }
        (!left.is_empty()).then(|| Rc::new(left))
    }

    /// Leave the variables that the class body `body`, whose parts are compiled
    /// next, declares itself out of the table, and answer what the end of the
    /// body puts back.
    // Cost: O(1) outside a nested package; else O(b), b = statements at the
    // body's own level, plus a copy of the table when one of its names is in it.
    pub(super) fn hide_homes_of_class_body(&mut self, body: &[Stmt]) -> PackageHomes {
        let around = self.package_homes.clone();
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl { name, .. } = stmt
                && let Some(homes) = self.package_homes.as_mut()
                && homes.contains_key(name)
            {
                Rc::make_mut(homes).remove(name);
            }
        }
        around
    }

    /// Hand the compiler of a routine or closure written here the variables of
    /// [`Self::declared_below_in_package`]. (The body of a class written here
    /// can declare one of them itself.)
    // Cost: as `declared_below_in_package`.
    pub(super) fn add_homes_declared_below(&self, sub: &mut Compiler) {
        for name in self.declared_below_in_package() {
            let homes = sub.package_homes.get_or_insert_default();
            Rc::make_mut(homes).insert(name.to_string(), Symbol::intern(&self.current_package));
        }
    }

    /// The variables that the body of the current package declares below this
    /// point. A routine written here means them, and what it finds under such
    /// a name when it is registered can be the variable of a scope around the
    /// package (`{ my $z; module M { our sub f { $z }; my $z } }`).
    // Cost: O(1) outside a package body; else O(d), d = the variables its
    // body declares.
    fn declared_below_in_package(&self) -> Vec<&str> {
        let Some(body) = self.package_body_frames() else {
            return Vec::new();
        };
        let nearer = self.local_scopes.get(body.end..).unwrap_or_default();
        let frames = self.local_scopes.get(body).unwrap_or_default();
        frames
            .iter()
            .flat_map(|frame| {
                let later = frame.declared_later().map(|(name, _)| name);
                // An `our` variable is in a store of its own, a constant in
                // this one too.
                later.filter(|name| !frame.declares_our(name) || frame.declares_constant(name))
            })
            .filter(|name| !nearer.iter().any(|frame| frame.declares(name)))
            .collect()
    }

    /// Hand a nested body's compiler the variables of enclosing package bodies
    /// that no scope of this chunk declares again.
    // Cost: O(1) outside a nested package; else O(d), d = variables this chunk
    // declares, plus a copy of the table when one of them is in it.
    pub(super) fn inherit_package_homes(&self, sub: &mut Compiler) {
        sub.around_body = self.body_around_nested_code();
        let Some(homes) = &self.package_homes else {
            return;
        };
        // The scopes from the current package's body on are nearer than any
        // enclosing body's. A class body's variables are in no frame.
        let (own_scopes, own_body) = match self.package_body_frame {
            Some(at) => (self.local_scopes.get(at..).unwrap_or_default(), None),
            None => (&self.local_scopes[..], Some(&self.package_own_lexicals)),
        };
        let hidden: Vec<&String> = own_scopes
            .iter()
            .flat_map(|frame| frame.all_declared_names())
            .chain(self.loop_params_of_package())
            .chain(own_body.into_iter().flat_map(|own| own.iter()))
            .filter(|name| homes.contains_key(*name))
            .collect();
        sub.package_homes = if hidden.is_empty() {
            Some(Rc::clone(homes))
        } else {
            let mut left = HashMap::clone(homes);
            for name in hidden {
                left.remove(name);
            }
            (!left.is_empty()).then(|| Rc::new(left))
        };
    }

    // Cost: O(s), s = the scopes open from the package's body on; O(1) outside
    // a package.
    fn body_around_nested_code(&self) -> Option<Rc<AroundBody>> {
        if self.package_own_lexicals.is_empty()
            && let Some(body) = self.package_body_frames()
        {
            let scopes = self.scopes_and_loops(body.start);
            return Some(Rc::new(AroundBody {
                package: Symbol::intern(&self.current_package),
                own: Rc::default(),
                scopes: scopes
                    .into_iter()
                    .map(|(at, frame)| (at.is_some_and(|at| body.contains(&at)), frame))
                    .collect(),
            }));
        }
        let (package, own, scopes) = match &self.around_body {
            _ if !self.package_own_lexicals.is_empty() => (
                Symbol::intern(&self.current_package),
                &self.package_own_lexicals,
                &[][..],
            ),
            Some(around) => (around.package, &around.own, around.scopes.as_slice()),
            None => return None,
        };
        // An attribute's code is compiled among the scopes around its class.
        let nearer = match self.package_body_frame {
            None => self.scopes_and_loops(0),
            Some(_) => Vec::new(),
        };
        let nearer = nearer.iter().map(|(_, frame)| (false, frame));
        Some(Rc::new(AroundBody {
            package,
            own: Rc::clone(own),
            scopes: scopes
                .iter()
                .map(|(body, frame)| (*body, frame))
                .chain(nearer)
                .filter(|(_, frame)| frame.all_declared_names().next().is_some())
                .map(|(body, frame)| (body, Rc::clone(frame)))
                .collect(),
        }))
    }

    /// The open scopes from number `from` on, each with its number, and a frame
    /// without one for the parameters of each open `for` loop among them.
    // Cost: O(s + p), s = the scopes, p = the parameters.
    fn scopes_and_loops(&self, from: usize) -> Vec<(Option<usize>, Rc<ScopeFrame>)> {
        let mut all = Vec::new();
        for at in from..=self.local_scopes.len() {
            let mut params = self.loop_params_around(at).peekable();
            if params.peek().is_some() {
                let frame = params.map(|name| (name.clone(), None)).collect();
                all.push((None, Rc::new(frame)));
            }
            if let Some(frame) = self.local_scopes.get(at) {
                all.push((Some(at), Rc::clone(frame)));
            }
        }
        all
    }

    /// Whether the site is in a block of the current package's body, also in one
    /// that `lexically_in_block` does not stand for (`do`, `try`, `given`).
    // Cost: O(s), s = the scopes open around the site.
    pub(super) fn in_block_of_package_body(&self) -> bool {
        self.package_body_frames()
            .and_then(|body| self.local_scopes.get(body.end..))
            .is_some_and(|inner| inner.iter().any(|frame| !frame.no_block))
    }

    /// The scope frames that make up the body of the package being compiled:
    /// more than one where a `CATCH` puts the body in a region of its own
    /// (`ScopeFrame::no_block`).
    // Cost: O(1).
    pub(super) fn package_body_frames(&self) -> Option<std::ops::Range<usize>> {
        let at = self.package_body_frame?;
        let open = self.local_scopes.get(at..).unwrap_or_default();
        let wraps = open.iter().take_while(|frame| frame.no_block).count();
        Some(at..at + (wraps + 1).min(open.len()))
    }

    /// Whether the body of the package being compiled, or one around it,
    /// declares the variable `name`: a routine further out may have the name
    /// too (`sub f { my $z; module M { my $z; our sub g { $z } } }`).
    // Cost: O(1).
    pub(super) fn package_body_has(&self, name: &str) -> bool {
        let Some(body) = self.package_body_frames() else {
            return false;
        };
        let homes = self.package_homes.as_deref();
        homes.is_some_and(|homes| homes.contains_key(name))
            || self.local_scopes[body]
                .iter()
                .any(|frame| frame.declares(name))
    }

    /// The variables of the routines around the type being compiled, as its
    /// methods and attribute defaults see them: without those that the body of
    /// the type declares, and those that mean an `our` variable here.
    // Cost: O(n), n = the routines' names.
    pub(super) fn hand_down_routine_scoped_names(&self, sub: &mut Compiler) {
        sub.routine_scoped_names.extend(
            self.routine_scoped_names_here()
                .filter(|name| !self.our_over_my.contains(*name))
                .filter(|name| {
                    !self
                        .type_body_scope
                        .as_ref()
                        .is_some_and(|body| body.contains_key(name.as_str()))
                })
                .cloned(),
        );
    }

    /// The free variables of `code` that a routine around it declares, by the
    /// `names` handed down to its compiler.
    // Cost: O(f), f = free variables of `code`.
    pub(super) fn note_routine_scoped_free(
        code: &mut crate::opcode::CompiledCode,
        names: &std::collections::HashSet<String>,
    ) {
        if names.is_empty() {
            return;
        }
        code.routine_scoped_free = code
            .free_var_syms
            .iter()
            .filter(|sym| sym.with_str(|name| names.contains(name)))
            .copied()
            .collect();
    }

    /// The term keys (`\K`) that the blocks open here inside a package body
    /// declare.
    // Cost: O(n), n = the names those blocks declare; O(1) outside a package.
    pub(super) fn terms_of_blocks_in_package_body(&self) -> Vec<String> {
        let blocks = self
            .package_body_frames()
            .and_then(|body| self.local_scopes.get(body.end..));
        let names = blocks.unwrap_or_default().iter();
        names
            .flat_map(|frame| frame.all_declared_names())
            .filter(|name| crate::term_names::term_spelling(name).is_some())
            .cloned()
            .collect()
    }

    /// The free terms of `code`, the chunk of a declaration standing here, and
    /// those an `EVAL` in it can name, that
    /// have one value for as long as the declaration does: `constants`, and the
    /// sigilless variables of a package body. Not those of the routines around
    /// it (`routines`), which bind them anew in each call.
    // Cost: O(f * p), f = those variables of `code`, p = `package_body_has`.
    pub(super) fn terms_bound_once(
        &self,
        code: &crate::opcode::CompiledCode,
        routines: &HashSet<String>,
        constants: &HashSet<String>,
    ) -> Vec<Symbol> {
        let bound_once = |key: &str| {
            crate::term_names::term_spelling(key).is_some_and(|name| {
                !routines.contains(key)
                    && (constants.contains(name)
                        || self.package_body_has(key)
                        || self.is_constant_around_type_body(name))
            })
        };
        let free = code.free_var_syms.iter().copied();
        let mut terms = Vec::new();
        for sym in free.chain(code.eval_reachable_syms()) {
            if sym.with_str(bound_once) && !terms.contains(&sym) {
                terms.push(sym);
            }
        }
        terms
    }

    /// The slots of the variables around the package body being compiled, and
    /// around the packages it stands in, that the sub with the bodies `keys`
    /// can name: freely, in its signature, or by string (`EVAL`). Empty for a
    /// sub in a block or a routine, which has aliases of its variables, and for
    /// one of a package that stands in a block or a routine.
    // Cost: O(k * (p * f + v)), k = `keys`, p = a signature's parameters, f =
    // the names they read, v = the variables in scope; O(1) elsewhere.
    pub(super) fn variables_around_package(&self, keys: &[Symbol]) -> Vec<(Symbol, u32)> {
        let mut out: Vec<(Symbol, u32)> = Vec::new();
        if self.package_body_frame.is_none()
            || self.package_in_block
            || self.declares_in_routine()
            || self.in_block_of_package()
        {
            return out;
        }
        let mut add = |sym: Symbol| {
            let name = sym.as_str();
            if let Some(slot) = self.local_map.get(name)
                && crate::env::is_user_variable_key(name)
                && !self.package_body_has(name)
                && !out.iter().any(|(known, _)| *known == sym)
            {
                out.push((sym, *slot));
            }
        };
        for key in keys {
            let Some(cf) = self.compiled_functions.get(key) else {
                continue;
            };
            let code = &cf.code;
            code.free_var_syms
                .iter()
                .chain(&code.free_var_writes)
                .chain(&code.free_var_rebinds)
                .for_each(|sym| add(*sym));
            cf.signature_free_vars().into_iter().for_each(&mut add);
            if code.static_name_lookup {
                self.local_slots_by_name()
                    .into_iter()
                    .filter(|(sym, _)| !code.locals_sym.contains(sym))
                    .for_each(|(sym, _)| add(sym));
            }
        }
        out
    }

    /// Hand a nested body's compiler the names that a block standing in a
    /// package body declares around it, of those the package's body or a scope
    /// around that declares too: the package store holds that variable, which
    /// the nested code does not mean (`CompiledCode::body_block_free`).
    // Cost: O(d * s), d = the names declared around the site, s = the scopes of
    // the body; O(1) outside a package body.
    pub(super) fn inherit_body_block_names(&self, sub: &mut Compiler) {
        // A variable of this routine is nearer than one of the block around it
        // for a closure. A sub holds it by name, and finds no other one.
        let hidden = |name: &String| {
            self.is_routine
                && !sub.is_routine
                && self.body_block_names.contains(name)
                && self.local_scopes.iter().any(|frame| frame.declares(name))
        };
        let names = self.body_block_names_here();
        let names: Vec<String> = names.filter(|name| !hidden(name)).cloned().collect();
        sub.body_block_names.extend(names);
        let mut add = |name: &String| {
            sub.body_block_names.insert(name.clone());
        };
        // The same for the variables of a closure that the body makes.
        if self.is_closure_block
            && !self.lexically_in_routine
            && let Some(around) = &self.around_body
        {
            let of_body = |name: &str| {
                let mut body = around.scopes.iter().filter(|(body, _)| *body);
                body.any(|(_, frame)| frame.declares(name))
            };
            let ours = |name: &str| self.local_scopes.iter().any(|f| f.declares_our(name));
            self.local_map
                .keys()
                .chain(
                    self.local_scopes
                        .iter()
                        .flat_map(|f| f.all_declared_names()),
                )
                .chain(&self.for_param_names)
                .filter(|name| of_body(name) && !ours(name))
                .for_each(&mut add);
        }
        if let Some(body) = self.package_body_frames() {
            let blocks = self.local_scopes.iter().skip(body.end).flat_map(|frame| {
                let names = frame.all_declared_names();
                // An `our` or a constant of the block is in the store.
                names.filter(|name| !frame.declares_our(name))
            });
            for name in blocks.chain(self.loop_params_of_package()) {
                // A variable of a scope around the body is in the store while
                // the statement with the block runs (`publish_slots_stmt_shadows`).
                if self.local_scopes[..body.end]
                    .iter()
                    .any(|frame| frame.declares(name))
                {
                    add(name);
                }
            }
        }
    }

    /// The table for a signature expression (a default, a `where`) of a
    /// routine declared here, whose signature declares `bound`.
    // Cost: as `inherit_package_homes`, plus O(h * b), h = the table, b = |bound|.
    pub(super) fn param_chunk_homes(&self, bound: &[String]) -> Vec<(Symbol, Symbol)> {
        if self.package_homes.is_none() {
            return Vec::new();
        }
        let mut chunk = Compiler::new();
        self.inherit_package_homes(&mut chunk);
        let mut homes = chunk.package_homes_table();
        homes.retain(|(name, _)| !bound.iter().any(|bound| name.as_str() == bound));
        homes
    }

    /// Fill `CompiledCode::package_homes`.
    // Cost: as `package_homes_table`.
    pub(super) fn record_package_homes(&mut self) {
        self.code.package_homes = self.package_homes_table();
    }

    // Cost: O(1) outside a nested package; else O(h log h), h = the table.
    fn package_homes_table(&self) -> Vec<(Symbol, Symbol)> {
        let Some(homes) = &self.package_homes else {
            return Vec::new();
        };
        let mut homes: Vec<(&String, &Symbol)> = homes.iter().collect();
        homes.sort_unstable_by_key(|(name, _)| *name);
        homes
            .into_iter()
            .map(|(name, package)| (Symbol::intern(name), *package))
            .collect()
    }
}
