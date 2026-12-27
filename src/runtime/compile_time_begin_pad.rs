//! The program's unit pad as a parse-time `BEGIN` reaches it (ADR-20166): the
//! containers of the unit's variables, and the routines the `BEGIN` declares
//! in its own body, which are lexical to its block. The loader takes what
//! those registered out of the routine registry again after the run, so the
//! unit does not see them.

use super::*;

/// See [`Interpreter::snapshot_routine_names`].
pub(super) struct RoutineNamesSnapshot {
    functions: Vec<(Symbol, std::sync::Arc<crate::ast::FunctionDef>)>,
    protos: Vec<(Symbol, std::sync::Arc<crate::ast::FunctionDef>)>,
    /// Those of the names the unit adopts already (`parse_installed_subs`):
    /// a top-level `proto` the parse installed (ADR-17558 §7.14).
    adopted: Vec<Symbol>,
    /// The `proto sub` marker set: the proto a run installs is marked there
    /// too, and a stale marker makes the unit's own registration of the
    /// name a redeclaration.
    proto_markers: std::sync::Arc<rustc_hash::FxHashSet<String>>,
}

impl RoutineNamesSnapshot {
    /// Whether the registry row `key` was `def` itself when the snapshot was
    /// taken.
    // Cost: O(f), f = rows in the snapshot.
    pub(super) fn holds_function_row(
        &self,
        key: Symbol,
        def: &std::sync::Arc<crate::ast::FunctionDef>,
    ) -> bool {
        self.functions
            .iter()
            .any(|(known, row)| *known == key && std::sync::Arc::ptr_eq(row, def))
    }
}

impl Interpreter {
    /// Bind the parse-composed lexical classes of the scopes around a
    /// parse-time `BEGIN`, each to its declaration-site key (ADR-20414;
    /// ADR-0047 D1), for its run; `restore` takes each previous binding.
    // Cost: O(t), t = those classes.
    pub(super) fn bind_parse_lexical_types(
        &mut self,
        types: &[(String, String)],
        restore: &mut Vec<(String, Option<Value>)>,
    ) {
        for (name, key) in types {
            let package = Value::package(crate::symbol::Symbol::intern(key));
            let previous = self.env.insert(name.clone(), package);
            restore.push((name.clone(), previous));
        }
    }

    /// Bind the values of the parse-made `my enum`s of the scopes around a
    /// parse-time `BEGIN` (ADR-20414), each under its enum-key spelling as
    /// the enum's run-time registration binds it, for its run; `restore`
    /// takes each previous binding.
    // Cost: O(n * v), n = those values, v = the variants of each one's enum.
    pub(super) fn bind_parse_lexical_enum_values(
        &mut self,
        values: &[(String, String)],
        restore: &mut Vec<(String, Option<Value>)>,
    ) {
        for (name, key) in values {
            // A qualified name (`G::q`) names its last part's value.
            let variant = crate::qualified::unqualified_part(crate::symbol::Symbol::intern(name)).resolve();
            let variant = variant.as_str();
            let Some((index, value)) = self.types.registry().enum_types.get(key).and_then(|variants| {
                variants
                    .iter()
                    .enumerate()
                    .find(|(_, (known, _))| known == variant)
                    .map(|(index, (_, value))| (index, value.clone()))
            }) else {
                continue;
            };
            let value = Value::enum_parts(
                crate::symbol::Symbol::intern(key),
                crate::symbol::Symbol::intern(variant),
                value,
                index,
            );
            // The short name goes in the enum-key namespace; a qualified one
            // is a plain env entry, as the declaration's run binds it.
            let bare = if variant.len() == name.len() {
                crate::runtime::enum_bare_names::enum_bare_key_for_insert(name)
            } else {
                name.clone()
            };
            let previous = self.env.insert(bare.clone(), value);
            restore.push((bare, previous));
        }
    }

    /// Bind the packages whose bodies are being parsed, by each name they go
    /// by there, to their stub type objects for the run of a parse-time
    /// `BEGIN` or constant in such a body, as rakudo's `$*PACKAGE` exists
    /// while its body is parsed (#20595). A name already bound is left alone;
    /// `restore` takes each previous binding.
    // Cost: O(d), d = enclosing package depth.
    pub(super) fn bind_parsing_packages(
        &mut self,
        packages: &[(String, String)],
        restore: &mut Vec<(String, Option<Value>)>,
    ) {
        for (name, full) in packages {
            if self.env.get(name.as_str()).is_none() {
                let package = Value::package(crate::symbol::Symbol::intern(full));
                let previous = self.env.insert(name.clone(), package);
                restore.push((name.clone(), previous));
            }
        }
    }

    /// The registry entries (routines and protos) whose base name is one of
    /// `names`, to put back with [`Self::restore_routine_names`].
    // Cost: O(r + p), r = registered routines, p = registered protos.
    pub(super) fn snapshot_routine_names(&self, names: &[String]) -> RoutineNamesSnapshot {
        let wanted = |key: &Symbol| {
            let base = crate::runtime::dispatch_resolve::function_key_base_sym(*key).as_str();
            names.iter().any(|name| name == base)
        };
        let adopted = names
            .iter()
            .map(|name| Symbol::intern(self.current_package_qualified(name)))
            .filter(|fq| self.dispatch.parse_installed_subs.contains(fq))
            .collect();
        let registry = self.types.routines();
        RoutineNamesSnapshot {
            adopted,
            proto_markers: registry.proto_subs_snapshot(),
            functions: registry
                .functions
                .iter_materialized()
                .filter(|(key, _)| wanted(key))
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
            protos: registry
                .proto_functions
                .iter()
                .filter(|(key, _)| wanted(key))
                .map(|(key, def)| (*key, def.clone()))
                .collect(),
        }
    }

    /// Take out the routines `names` of the scopes around a nested `BEGIN`
    /// that the run installed (#20166): the registry gets `snapshot` back,
    /// and the unit adopts none of them (`parse_installed_subs`).
    // Cost: as [`Self::restore_routine_names`], plus O(n), n = `names`.
    pub(super) fn restore_scope_routines(&mut self, names: &[String], snapshot: RoutineNamesSnapshot) {
        let adopted = snapshot.adopted.clone();
        self.restore_routine_names(names, snapshot);
        for name in names {
            let fq = Symbol::intern(self.current_package_qualified(name));
            if !adopted.contains(&fq) {
                self.dispatch.parse_installed_subs.remove(&fq);
            }
        }
    }

    /// Make the registry entries whose base name is one of `names` what
    /// `snapshot` holds again: drop what was registered since, and put back
    /// what was replaced.
    // Cost: O(r + p + m), r = registered routines, p = registered protos,
    // m = `proto sub` markers.
    pub(super) fn restore_routine_names(&mut self, names: &[String], snapshot: RoutineNamesSnapshot) {
        // The restore rewrites these base names (ADR-21203: materialize first).
        for name in names {
            self.materialize_pending_base(Symbol::intern(
                crate::runtime::dispatch_resolve::function_key_base_name(name),
            ));
        }
        let wanted = |key: &Symbol| {
            let base = crate::runtime::dispatch_resolve::function_key_base_sym(*key).as_str();
            names.iter().any(|name| name == base)
        };
        let stale_functions: Vec<Symbol> =
            self.types.routines().functions.keys_materialized().filter(|key| wanted(key)).copied().collect();
        let stale_protos: Vec<Symbol> =
            self.types.routines().proto_functions.keys().filter(|key| wanted(key)).copied().collect();
        {
            let mut registry = self.types.routines_mut();
            let functions = registry.functions_mut();
            for key in stale_functions {
                functions.remove(&key);
            }
            for (key, def) in snapshot.functions {
                functions.insert(key, def);
            }
        }
        {
            let mut registry = self.types.routines_mut();
            let protos = registry.proto_functions_mut();
            for key in stale_protos {
                protos.remove(&key);
            }
            for (key, def) in snapshot.protos {
                protos.insert(key, def);
            }
        }
        let before = snapshot.proto_markers;
        let wanted_marker = |key: &String| wanted(&Symbol::intern(key));
        let changed = {
            let registry = self.types.routines();
            let now = registry.proto_subs_snapshot();
            now.iter()
                .chain(before.iter())
                .any(|key| wanted_marker(key) && now.contains(key) != before.contains(key))
        };
        if changed {
            let mut registry = self.types.routines_mut();
            registry.proto_subs_retain(|key| !wanted_marker(key) || before.contains(key));
            for key in before.iter().filter(|key| wanted_marker(key)) {
                if !registry.proto_subs_contains(key) {
                    registry.proto_subs_insert(key.clone());
                }
            }
        }
        self.invalidate_fn_resolution();
    }




}

/// Name the `@`/`%` variable `name`'s parse-time container `start` after
/// it, as the run's `my @x` names its fresh container: `.VAR.name` reads
/// the aggregate's descriptor name (#20883). One a declaration already
/// named keeps its name; an anonymous one ("element") takes the
/// variable's.
// Cost: O(1).
pub(super) fn name_pad_aggregate(start: &Value, name: &str) {
    if !name.starts_with(['@', '%']) {
        return;
    }
    let mut aggregate = match start.view() {
        ValueView::ContainerRef(cell) => cell.load(),
        _ => start.clone(),
    };
    let anonymous = match aggregate.view() {
        ValueView::Array(data, _) => data.descriptor_name.as_deref().is_none_or(|n| n == "element"),
        ValueView::Hash(data) => data.descriptor_name.as_deref().is_none_or(|n| n == "element"),
        _ => false,
    };
    if anonymous {
        aggregate.stamp_descriptor_name(name);
    }
}

/// A new unit-pad container for the unit variable `name` (ADR-20166 §2.1),
/// in its static state: a Scalar cell holding `Any`, an empty `Array` or
/// `Hash`. An array's or a hash's node is its container: every copy of
/// the value writes through to it (ADR-16595).
// Cost: O(1).
pub(super) fn unit_pad_container(name: &str) -> Value {
    match name.as_bytes().first() {
        Some(b'@' | b'%') => parse_time_var_start(name),
        _ => Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            parse_time_var_start(name),
        ))),
    }
}

/// The value a plain `my` variable named `name` (the compiler's name:
/// `x`, `@a`, `%h`) holds before anything is assigned to it.
// Cost: O(1).
pub(super) fn parse_time_var_start(name: &str) -> Value {
    match name.as_bytes().first() {
        Some(b'@') => Value::real_array(Vec::new()),
        Some(b'%') => Value::hash(crate::value::HashData::default()),
        _ => Value::package(crate::sym!("Any")),
    }
}

impl Interpreter {
    /// Publish `value`, the unit-pad container of the program's top-level
    /// `our` variable `name` (the compiler's name), as its `GLOBAL` stash
    /// entry, as the declaration of an `our` scalar does when it runs
    /// (`OpCode::DeclareOurScalar`): under its bare
    /// name, `GLOBAL::name` and the package-variable table. The declaration
    /// then finds and adopts it (ADR-20414 B1).
    // Cost: O(1) hashed inserts.
    pub(super) fn publish_parse_time_our_var(&mut self, name: &str, value: &Value) {
        crate::value::name_container_cell(value, name);
        self.env.insert(name.to_string(), value.clone());
        self.env.insert(format!("GLOBAL::{name}"), value.clone());
        self.set_our_var(name.to_string(), value.clone());
    }

    /// The container of `name` (the compiler's name), a `my` variable plain
    /// but for its core type `ty`, in its static state, as rakudo's `BEGIN`
    /// sees it: a Scalar holding the type object and constrained to it, or
    /// an empty `Array[ty]` / `Hash[ty]` (ADR-20414).
    // Cost: O(1).
    pub(super) fn typed_begin_start(&mut self, name: &str, ty: &str) -> Value {
        match name.as_bytes().first() {
            Some(b'@' | b'%') => {
                let info = Self::parse_container_constraint(name, ty);
                self.tag_container_metadata(parse_time_var_start(name), info)
            }
            _ => crate::ast::host_factory::with_typed_scalar(name, ty, crate::value::make_scalar_cell),
        }
    }

    /// The container a `BEGIN` leaves for `name`, whose container `value` it
    /// ran against, when the variable is a native scalar: a new one in its
    /// static state. rakudo gives each `BEGIN` a frame of its own for a
    /// native lexical and drops what was stored there (#23445). `None` for
    /// any other variable.
    // Cost: O(1).
    pub(super) fn native_begin_start(&mut self, name: &str, value: &Value) -> Option<Value> {
        let ValueView::ContainerRef(cell) = value.view() else {
            return None;
        };
        let ty = crate::value::lookup_cell_constraint(&cell)?;
        crate::native_types::is_core_native_type_name(&ty.ty)
            .then(|| self.typed_begin_start(name, &ty.ty))
    }
}

/// What a parameter declared with `type_constraint` holds at BEGIN time:
/// its nominal type object, `Any` for an untyped one.
// Cost: O(len(type_constraint)).
pub(super) fn param_begin_time_value(type_constraint: Option<&str>) -> Value {
    let base = type_constraint
        .map(|tc| tc.split(['(', '[']).next().unwrap_or(tc))
        .map(|tc| {
            crate::type_smiley::strip_type_smiley(tc)
        })
        .filter(|tc| !tc.is_empty())
        .unwrap_or("Any");
    Value::package(crate::symbol::Symbol::intern(base))
}

/// Whether `name` (the compiler's name) is an ordinary variable name: an
/// identifier after an optional `@`/`%`, not `_`, a placeholder or a
/// match/error variable, which a block always has of its own.
// Cost: O(1).
pub(super) fn ordinary_var_name(name: &str) -> bool {
    let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
    bare.chars().next().is_some_and(char::is_alphabetic)
}


/// The variables `begin` declares when it is a bare `BEGIN my $x = EXPR`
/// or `BEGIN my ($a, @b) = EXPR` of plain variables (ADR-18342 D5), by
/// the compiler's names; none otherwise. With `uninitialized_ok` (the
/// program's own parse) a plain `BEGIN my @a` with no initializer counts
/// too (ADR-20414).
// Cost: O(v), v = the variables of the declaration.
pub(super) fn begin_declared_vars(begin: &Stmt, uninitialized_ok: bool) -> Vec<String> {
    let Stmt::Phaser { bare: true, body, .. } = begin else {
        return Vec::new();
    };
    match body.as_slice() {
        [Stmt::VarDecl {
            name,
            type_constraint,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            has_initializer,
            marks,
            bind: None,
            constant: None,
            ..
        }] if (type_constraint.is_none() || begin_declared_type(begin).is_some())
            && (*has_initializer || (uninitialized_ok && marks.is_plain())) =>
        {
            vec![name.clone()]
        }
        [Stmt::Ast(node)]
            if matches!(node.as_ref(), crate::ast::parsed::ParsedStmt::SignatureDecl(_)) =>
        {
            match node.as_ref() {
            crate::ast::parsed::ParsedStmt::SignatureDecl(decl)
                if plain_assigned_group(decl) =>
            {
                decl.vars.iter().map(|var| var.name.clone()).collect()
            }
            _ => Vec::new(),
        }
        }
        // `BEGIN EXPR` whose expression declares plain variables (`(my $f =
        // ...)`), on the program's own parse (#20166).
        body if uninitialized_ok => crate::ast::begin_expr_decls::expression_declared_vars(body)
            .map(|decls| {
                decls
                    .into_iter()
                    .filter_map(crate::ast::begin_expr_decls::decl_name)
                    .map(str::to_string)
                    .collect()
            })
            .unwrap_or_default(),
        _ => Vec::new(),
    }
}

/// The type of the variable `begin` declares, when it is a bare `BEGIN
/// my T $x = EXPR` plain but for a core type or a class the parse
/// composed (`my Int $x`, `my uint8 @a`): the run starts it from its
/// typed container, so what `EXPR` gives is checked against it as the
/// declaration checks it (ADR-20414).
// Cost: O(t), t = length of the type name.
pub(super) fn begin_declared_type(begin: &Stmt) -> Option<String> {
    let Stmt::Phaser { bare: true, body, .. } = begin else {
        return None;
    };
    match body.as_slice() {
        [decl @ Stmt::VarDecl { type_constraint: Some(_), .. }] => {
            crate::parser::begin_declared_typed_var(decl).map(|(_, ty)| ty)
        }
        _ => None,
    }
}

/// Whether `begin` is a bare `BEGIN` of one variable declaration (`BEGIN
/// my $x = EXPR`), the shape a nested one declares into its own scope
/// with (ADR-20414).
// A code variable counts (`BEGIN my &f = { ... }`): its replay holds the
// routine as a `RakuAST::Literal`.
// TODO: a nested `BEGIN my ($a, @b) = EXPR` too, once the scope table
// notes a destructuring declaration's variables.
// Cost: O(1).
pub(super) fn begin_declares_one_var(begin: &Stmt) -> bool {
    matches!(
        begin,
        Stmt::Phaser { bare: true, body, .. }
            if matches!(body.as_slice(), [Stmt::VarDecl { .. }])
    )
}

/// Whether `decl` is `my ($a, @b, &c) = EXPR`: plain variables, no type,
/// trait, default or nested group, assigned rather than bound.
// TODO: a hash element needs the hash's pairs in its replay.
// Cost: O(v), v = the variables of the declaration.
fn plain_assigned_group(decl: &crate::ast::SignatureDecl) -> bool {
    !decl.is_state
        && !decl.is_our
        && decl.type_constraint.is_none()
        && decl.group_default.is_none()
        && !decl.has_nested_group
        && decl.init.as_ref().is_some_and(|init| !init.is_binding)
        && decl.vars.iter().all(|var| {
            !var.is_slurpy
                && !var.is_optional
                && !var.is_named
                && !var.sigilless
                && var.default.is_none()
                && var.per_var_type_constraint.is_none()
                && var.where_constraint.is_none()
                && var.literal_value.is_none()
                && var.param_trait.is_none()
                && !var.name.starts_with(['*', '%'])
        })
}

/// The name a declared variable is assigned under while the `BEGIN`
/// runs: its own, or for a code element (`&b`) a scalar alias. The
/// fragment compiles a store to an undeclared `&b` as read-only, and the
/// run only needs the value, which the replay declares as `&b`.
// Cost: O(n), n = length of `name`.
pub(super) fn declared_run_name(name: &str) -> String {
    match name.strip_prefix('&') {
        Some(bare) => format!("begin·code·{bare}"),
        None => name.to_string(),
    }
}

/// `lowered`, the lowered bare `BEGIN` that declares `declares`, as a
/// `BEGIN` block that assigns them instead (see
/// [`begin_declared_vars`]): its declarations of them become
/// assignments, or go when they only declare. (A group's element is
/// declared with its value as the expression, `has_initializer` unset.)
// Cost: O(s), s = the statements of the lowered body.
pub(super) fn begin_declaration_as_assignment(
    mut lowered: Vec<Stmt>,
    declares: &[String],
) -> Vec<Stmt> {
    if declares.is_empty() {
        return lowered;
    }
    if let [Stmt::Phaser { bare, body, .. }] = lowered.as_mut_slice() {
        // Declarations in the expression of a `BEGIN EXPR` (#20166): each
        // becomes an assignment where it stands. A body this does not
        // rewrite whole takes the shapes below.
        if crate::ast::begin_expr_decls::sole_statement(body).is_some() {
            let mut rewritten = body.clone();
            if crate::ast::begin_expr_decls::declarations_as_assignments(
                &mut rewritten,
                declares,
                &|name| declared_run_name(name),
            ) {
                *body = rewritten;
                *bare = false;
                return lowered;
            }
        }
        let statements = match body.as_mut_slice() {
            [crate::ast::sequence!(parts)] => std::mem::take(parts),
            _ => std::mem::take(body),
        };
        *body = statements
            .into_iter()
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name,
                    expr,
                    has_initializer,
                    ..
                } if declares.contains(&name) => {
                    let name = declared_run_name(&name);
                    (has_initializer
                    || !matches!(&expr, crate::ast::Expr::Literal(v) if v.is_nil()))
                    .then(|| Stmt::Assign {
                        name,
                        expr,
                        op: crate::ast::AssignOp::Assign,
                        target_is_sigilless: false,
                    })
                }
                // A code element declared ahead of the right side is assigned
                // under its alias too.
                Stmt::Assign {
                    name,
                    expr,
                    op,
                    target_is_sigilless,
                } if name.starts_with('&') && declares.contains(&name) => Some(Stmt::Assign {
                    name: declared_run_name(&name),
                    expr,
                    op,
                    target_is_sigilless,
                }),
                other => Some(other),
            })
            .collect();
        // What the body reads of a code element (a group declaration's
        // value, `(&a, $b)`) reads its alias too.
        let mut aliases = CodeElementAliases(declares);
        crate::ast_visit::VisitMut::visit_stmts_mut(&mut aliases, body);
        *bare = false;
    }
    lowered
}

/// Rewrites a read of a declared code element (`&b`) into a read of the
/// scalar alias it is assigned under while the `BEGIN` runs
/// ([`crate::runtime::compile_time_begin_pad::declared_run_name`]).
struct CodeElementAliases<'a>(&'a [String]);

impl crate::ast_visit::VisitMut for CodeElementAliases<'_> {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // An initializer (a group's `@__destructure_tmp__ = EXPR`, or the
        // aliased `&b = EXPR` itself) is read before the elements exist: a
        // `&b` in it names something else.
        let initializer = match stmt {
            Stmt::VarDecl { name, .. } => name.contains("__destructure_tmp__"),
            Stmt::Assign { name, .. } => self
                .0
                .iter()
                .any(|declared| *name == declared_run_name(declared)),
            _ => false,
        };
        if initializer {
            return;
        }
        crate::ast_visit::walk_stmt_mut(self, stmt);
    }

    fn visit_expr_mut(&mut self, expr: &mut crate::ast::Expr) {
        if let crate::ast::Expr::CodeVar(name) = expr {
            let sigiled = format!("&{name}");
            if self.0.contains(&sigiled) {
                *expr = crate::ast::Expr::Var(declared_run_name(&sigiled));
                return;
            }
        }
        crate::ast_visit::walk_expr_mut(self, expr);
    }
}
