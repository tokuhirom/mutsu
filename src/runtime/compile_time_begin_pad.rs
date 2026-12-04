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
}

impl Interpreter {
    /// The registry entries (routines and protos) whose base name is one of
    /// `names`, to put back with [`Self::restore_routine_names`].
    // Cost: O(r + p), r = registered routines, p = registered protos.
    pub(super) fn snapshot_routine_names(&self, names: &[String]) -> RoutineNamesSnapshot {
        let wanted = |key: &Symbol| {
            let base = crate::runtime::dispatch_resolve::function_key_base_name(key.as_str());
            names.iter().any(|name| name == base)
        };
        let registry = self.routines();
        RoutineNamesSnapshot {
            functions: registry
                .functions
                .iter()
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

    /// Make the registry entries whose base name is one of `names` what
    /// `snapshot` holds again: drop what was registered since, and put back
    /// what was replaced.
    // Cost: O(r + p), r = registered routines, p = registered protos.
    pub(super) fn restore_routine_names(&mut self, names: &[String], snapshot: RoutineNamesSnapshot) {
        let wanted = |key: &Symbol| {
            let base = crate::runtime::dispatch_resolve::function_key_base_name(key.as_str());
            names.iter().any(|name| name == base)
        };
        let stale_functions: Vec<Symbol> =
            self.routines().functions.keys().filter(|key| wanted(key)).copied().collect();
        let stale_protos: Vec<Symbol> =
            self.routines().proto_functions.keys().filter(|key| wanted(key)).copied().collect();
        {
            let mut registry = self.routines_mut();
            let functions = registry.functions_mut();
            for key in stale_functions {
                functions.remove(&key);
            }
            for (key, def) in snapshot.functions {
                functions.insert(key, def);
            }
        }
        {
            let mut registry = self.routines_mut();
            let protos = registry.proto_functions_mut();
            for key in stale_protos {
                protos.remove(&key);
            }
            for (key, def) in snapshot.protos {
                protos.insert(key, def);
            }
        }
        self.invalidate_fn_resolution();
    }


    /// A new unit-pad container for the unit variable `name` (ADR-20166 §2.1),
    /// in its static state: a Scalar cell holding `Any`, an empty `Array` or
    /// `Hash`. An array's or a hash's node is its container: every copy of
    /// the value writes through to it (ADR-16595).
    // Cost: O(1).
    pub(super) fn unit_pad_container(name: &str) -> Value {
        match name.as_bytes().first() {
            Some(b'@' | b'%') => Self::parse_time_var_start(name),
            _ => Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                Self::parse_time_var_start(name),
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
            _ => Value::package(crate::symbol::Symbol::intern("Any")),
        }
    }
}

impl Interpreter {
    /// What a parameter declared with `type_constraint` holds at BEGIN time:
    /// its nominal type object, `Any` for an untyped one.
    // Cost: O(len(type_constraint)).
    pub(super) fn param_begin_time_value(type_constraint: Option<&str>) -> Value {
        let base = type_constraint
            .map(|tc| tc.split(['(', '[']).next().unwrap_or(tc))
            .map(|tc| {
                tc.strip_suffix(":D")
                    .or_else(|| tc.strip_suffix(":U"))
                    .or_else(|| tc.strip_suffix(":_"))
                    .unwrap_or(tc)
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
}
