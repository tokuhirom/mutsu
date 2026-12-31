mod lazy_pipe_ctors;
pub(crate) use lazy_pipe_ctors::LazyListLazyPipeCtorsExt;
mod mixin_wrapped_methods;
mod core_io_candidates;
mod operator_scope;
mod otf_call_entry;
pub(crate) use otf_call_entry::{OtfCallEntry, OtfCallKey};
mod parametric_role_pun_memo;
pub(crate) use parametric_role_pun_memo::ParamRolePunEntries;
mod plain_fn_resolve_memo;
mod proto_resolve_memo;
mod proto_token_memo;
pub(crate) use proto_resolve_memo::ProtoResolveMemo;
pub(crate) mod registry_gen;
/// The classes the program declared, one table for every thread.
pub(crate) mod user_declared_classes;
/// A world table shared live by every thread (ADR-17216).
pub(crate) mod world_cell;
/// The `our` variable store as a world table (ADR-17216 slice 4b).
pub(crate) mod our_var_table;
/// Serialises type declarations against the shared world registry.
pub(crate) mod world_decl_lock;
/// Elastic worker pool for short-lived user tasks (ADR-0020, ADR-0123).
pub(crate) mod stack_id;
pub(crate) mod unbounded_range;
mod package_type_names;
mod undeclared_names;
pub(crate) mod dynamic_postdeclaration;
pub(crate) mod experimental_pragma;
pub(crate) mod undeclared_routines;
mod unicode;
mod unicode_name_prop;
mod unit_multi_scope;
mod unit_multi_scope_imports;
mod unit_private_routines;
mod user_method_probe_memo;
pub(crate) mod utf8_c8;
pub(crate) mod utils;
pub(crate) mod value_iterator;
mod which_identity;
pub(crate) mod worker_pool;
mod worker_warm_caches;
