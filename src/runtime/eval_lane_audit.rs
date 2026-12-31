//! Debug builds check that the lane for reading units (`eval_reads_lane`)
//! skipped nothing that mattered (ADR-23291 A1.6): they take the snapshots
//! `isolated_eval_unit` takes, put them back after the unit, and assert that
//! this changed nothing. A difference names the table and the entry.

use super::system_eval_string::EvalTypeSnapshot;
use super::*;
use std::collections::BTreeSet;
use std::sync::Arc;

pub(super) struct LaneAudit {
    routines: RoutineRegistrySnapshot,
    callable_ids: Arc<rustc_hash::FxHashMap<Symbol, i64>>,
    types: EvalTypeSnapshot,
    env: crate::env::Env,
}

/// The entries the rollback of an `EVAL` unit adds or takes away.
#[derive(PartialEq)]
struct Tables {
    functions: BTreeSet<String>,
    protos: BTreeSet<String>,
    tokens: BTreeSet<String>,
    classes: BTreeSet<String>,
    roles: BTreeSet<String>,
    callable_ids: BTreeSet<String>,
}

impl Interpreter {
    // Cost: O(t + m), t = registry tables, m = classes with method rows.
    pub(super) fn begin_lane_audit(&mut self) -> LaneAudit {
        LaneAudit {
            routines: self.snapshot_routine_registry(),
            callable_ids: self.module.module_toplevel.callable_ids.clone(),
            types: self.snapshot_eval_types(),
            env: self.env.clone(),
        }
    }

    // Cost: O(R + T), R = registered routines, T = registered types.
    pub(super) fn end_lane_audit(&mut self, audit: LaneAudit, ran: &Result<Value, RuntimeError>) {
        let LaneAudit {
            routines,
            callable_ids,
            types,
            env,
        } = audit;
        let new_code: Vec<String> = self
            .env
            .keys()
            .filter(|key| {
                key.with_str(|name| {
                    name.starts_with('&') || name.starts_with("__mutsu_eval_role::")
                }) && env.get_sym(**key).is_none()
            })
            .map(|key| key.resolve())
            .collect();
        assert!(
            new_code.is_empty(),
            "the EVAL reads lane left the environment entries {new_code:?}"
        );
        let left = self.audited_tables();
        let functions = Arc::clone(&routines.0);
        self.restore_routine_registry_eval(routines);
        self.restore_callable_ids(&callable_ids, &functions);
        let now = self.env.clone();
        self.restore_eval_types(types, ran, &HashSet::new(), &now, &env);
        let restored = self.audited_tables();
        for (table, left, restored) in [
            ("functions", &left.functions, &restored.functions),
            ("protos", &left.protos, &restored.protos),
            ("tokens", &left.tokens, &restored.tokens),
            ("classes", &left.classes, &restored.classes),
            ("roles", &left.roles, &restored.roles),
            ("callable ids", &left.callable_ids, &restored.callable_ids),
        ] {
            let differ: Vec<&String> = left.symmetric_difference(restored).collect();
            assert!(
                differ.is_empty(),
                "the rollback of an EVAL unit in the reads lane would change {table}: {differ:?}"
            );
        }
    }

    // Cost: O(R + T).
    fn audited_tables(&self) -> Tables {
        let routines = self.types.routines();
        let types = self.types.registry();
        let names = |keys: &mut dyn Iterator<Item = &Symbol>| keys.map(|k| k.resolve()).collect();
        Tables {
            functions: names(&mut routines.functions.keys_materialized()),
            protos: names(&mut routines.proto_functions.keys()),
            tokens: names(&mut routines.token_defs.keys()),
            classes: types.classes.keys().map(ToString::to_string).collect(),
            roles: types.roles.keys().map(ToString::to_string).collect(),
            callable_ids: names(&mut self.module.module_toplevel.callable_ids.keys()),
        }
    }
}
