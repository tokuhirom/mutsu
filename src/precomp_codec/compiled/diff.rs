//! Field-by-field comparison of two `CompiledCode`s, for the verify mode's
//! diagnostic: which field of which routine differs, not just which byte.

use crate::opcode::{CompiledCode, CompiledFns};

/// `Symbol(821: "x")` -> `Symbol("x")`: interner ids differ between sessions, so
/// the first divergence of two renderings would otherwise always be an id.
fn strip_symbol_ids(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(i) = rest.find("Symbol(") {
        let (head, tail) = rest.split_at(i + "Symbol(".len());
        out.push_str(head);
        let digits = tail.bytes().take_while(u8::is_ascii_digit).count();
        rest = if tail[digits..].starts_with(": ") {
            &tail[digits + 2..]
        } else {
            tail
        };
    }
    out.push_str(rest);
    out
}

/// Drop the `upvalue_index_candidates: [...]` lists from a rendering: they are
/// compile-time scratch the encoding leaves out, so a difference in them is
/// never the difference the verify mode found (#21821).
fn strip_unencoded(s: &str) -> String {
    const FIELD: &str = "upvalue_index_candidates: [";
    let mut out = String::with_capacity(s.len());
    let mut rest = s;
    while let Some(i) = rest.find(FIELD) {
        out.push_str(&rest[..i]);
        let tail = &rest[i + FIELD.len()..];
        rest = tail.find(']').map_or("", |end| &tail[end + 1..]);
    }
    out.push_str(rest);
    out
}

/// The first field that differs between `a` and `b` (compared by `Debug`), as
/// `field: <a> != <b>` with both sides truncated.
// Cost: O(n), n = size of the chunks (each field rendered once per side).
pub(crate) fn first_code_difference(a: &CompiledCode, b: &CompiledCode) -> Option<String> {
    macro_rules! cmp_serde {
        ($($field:ident),* $(,)?) => {
            $(
                let enc = |c: &CompiledCode| crate::precomp_codec::encode(&bincode::serde::Compat(&c.$field)).ok();
                if enc(a) != enc(b) {
                    return Some(format!("{} differs", stringify!($field)));
                }
            )*
        };
    }
    macro_rules! cmp_sorted {
        ($($field:ident),* $(,)?) => {
            $(
                let render = |c: &CompiledCode| {
                    let mut items: Vec<String> = c.$field.iter().map(|e| format!("{e:?}")).collect();
                    items.sort();
                    items
                };
                let (ra, rb) = (render(a), render(b));
                if ra != rb {
                    return Some(format!("{}: {:?} != {:?}", stringify!($field), ra, rb));
                }
            )*
        };
    }
    macro_rules! cmp {
        ($($field:ident),* $(,)?) => {
            $(
                // Compared by encoding (sorted where the field holds hash
                // maps), shown by `Debug`.
                let same = match (crate::precomp_codec::encode(&a.$field), crate::precomp_codec::encode(&b.$field)) {
                    (Ok(x), Ok(y)) => x == y,
                    _ => format!("{:?}", a.$field) == format!("{:?}", b.$field),
                };
                if !same {
                    let (da, db) = (
                        strip_unencoded(&strip_symbol_ids(&format!("{:?}", a.$field))),
                        strip_unencoded(&strip_symbol_ids(&format!("{:?}", b.$field))),
                    );
                    let at = da.bytes().zip(db.bytes()).position(|(x, y)| x != y).unwrap_or(0);
                    let lo = at.saturating_sub(80);
                    let hi = |s: &str| (at + 160).min(s.len());
                    return Some(format!(
                        "{}: {} != {}",
                        stringify!($field),
                        da.get(lo..hi(&da)).unwrap_or(&da),
                        db.get(lo..hi(&db)).unwrap_or(&db)
                    ));
                }
            )*
        };
    }
    // Nested chunks are compared field by field too, so the report names the
    // field that differs rather than the first `Debug` divergence (a hash set
    // renders in iteration order).
    if a.closure_compiled_codes.len() != b.closure_compiled_codes.len() {
        return Some("closure_compiled_codes differ in length".to_string());
    }
    for (i, (ca, cb)) in a
        .closure_compiled_codes
        .iter()
        .zip(&b.closure_compiled_codes)
        .enumerate()
    {
        if let Some(diff) = first_code_difference(ca, cb) {
            return Some(format!("closure_compiled_codes[{i}] {diff}"));
        }
    }
    if let Some(diff) = class_plans_difference(&a.class_decl_plans, &b.class_decl_plans) {
        return Some(diff);
    }
    cmp!(
        ops,
        op_lines,
        source_file,
        emit_line,
        constants,
        sub_decl_plans,
        class_decl_plans,
        role_decl_plans,
        proto_decl_plans,
        token_decl_plans,
        decl_plans,
        trir_call_sites,
        reduction_specs,
        locals,
        locals_sym,
        binding_descs,
        state_locals,
        our_locals,
        param_bind_names,
        scalar_bind_locals,
        param_local_slots,
        lex_scopes,
        compiled_fns,
        atomic_env_sync_locals,
        named_arg_specs,
        closure_escapes,
        is_routine,
        lexically_in_routine,
        method_fatal_pragma,
        caller_topic_dynamic,
        succeed_passes_through,
        reads_topic,
        mentions_native_scalar_type_name,
        uses_routine_state,
        sets_routine_state,
        source_line,
        is_pointy_block,
        is_whatever_code,
        pointy_alias_param,
        immutable_topic,
        topic_site_decided,
        writes_topic,
        declared_in_routine,
        outer_is_unit,
        unit_mainline,
        owed_arg_masks,
        declared_in_block,
        reads_args_array,
        reads_args_hash,
        has_env_writes,
        may_capture_outer_vars,
        needs_env_sync,
        state_meta_unread,
        state_env_free,
        env_consumer_slots,
        dup_named_locals,
        has_dup_named_locals,
        free_var_syms,
        free_var_parent_slots,
        upvalue_parent_slots,
        outer_ref_names,
        free_var_writes,
        forced_free_var_syms,
        forced_free_var_writes,
        free_var_container_writes,
        free_var_call_arg_syms,
        named_sub_captures,
        lexical_routines,
        amp_shadowed_calls,
        routine_shadowed_calls,
        lexsub_refs,
        code_var_upvalue_reads,
        lexical_subtree,
        closures_name_inner_routines,
        nested_routine_free_reads,
        bounded_lazy_decl_plans,
        lazy_body_env_sync_slots,
        lazy_decl_reads,
        nested_routine_free_writes,
        nested_sub_written_free,
        needs_cell_named_sub,
        needs_cell_ref_capture_slots,
        container_ref_capture_syms,
        needs_cell_named_sub_free,
        escaping_our_sub_captures,
        needs_cell_escaping_our_sub,
        needs_cell_escaping_our_sub_free,
        escaping_our_env_params,
        captured_mutated_locals,
        needs_cell_locals,
        needs_cell_unvouched_locals,
        needs_cell_captured_containers,
        needs_cell_regex,
        authoritative_free_vars,
        routine_scoped_free,
        self_capture_decl_locals,
        captures_own_declaration,
        unscoped_amp_reads,
        bound_amp_reads,
        needs_cell_free_vars,
        has_calls,
        has_once,
        uses_callframe,
        uses_samewith,
        needs_reflective_capture,
        static_name_lookup,
        eval_mainline_closure,
        uses_dispatcher,
        may_observe_named_slurpy,
        reads_routine_magical,
        is_supply_block_body,
        eval_context_target_callable_id,
        supply_emitter_sym,
        upvalue_syms,
        env_only_decls,
        const_syms,
        rebound_slots,
        rebound_free_names,
        outer_captures,
        numeric_operand_names,
        interp_part_names,
        free_var_rebinds,
    );
    cmp_serde!(stmt_pool, proto_token_plans,);
    if format!("{:?}", a.declarator_doc) != format!("{:?}", b.declarator_doc) {
        return Some("declarator_doc differs".to_string());
    }
    // Hash sets and maps compare as sorted element lists: their encoding is
    // sorted, their iteration order is not.
    let hidden = |c: &CompiledCode| {
        c.unit_hidden_lexicals.as_ref().map(|set| {
            let mut names: Vec<String> = set.iter().map(|s| s.resolve()).collect();
            names.sort();
            names
        })
    };
    if hidden(a) != hidden(b) {
        return Some(format!(
            "unit_hidden_lexicals: {:?} != {:?}",
            hidden(a),
            hidden(b)
        ));
    }
    cmp_sorted!(
        param_locals,
        atomic_target_syms,
        rw_arg_env_sync_syms,
        multi_scope_slots,
        my_declared_sym,
        dynamic_declared_sym,
        dynamic_toplevel_declared_sym,
        my_declared_enum_sym,
        enclosing_enum_key_syms,
        for_loop_param_syms,
        expr_declared_syms,
        outer_code_var_names,
        eval_scope_names,
        block_scope_protected_slots,
    );
    None
}

/// The first difference between two compiled units: the mainline, then each
/// routine (by key) and its nested routines.
// Cost: O(n), n = size of the compiled units.
pub(crate) fn first_difference(
    a: &(CompiledCode, CompiledFns),
    b: &(CompiledCode, CompiledFns),
) -> Option<String> {
    if let Some(diff) = first_code_difference(&a.0, &b.0) {
        return Some(format!("mainline {diff}"));
    }
    fns_difference(&a.1, &b.1)
}

fn fns_difference(a: &CompiledFns, b: &CompiledFns) -> Option<String> {
    let mut keys: Vec<_> = a.keys().map(|k| k.as_str()).collect();
    keys.sort();
    let b_keys: std::collections::BTreeSet<&str> = b.keys().map(|k| k.as_str()).collect();
    for key in keys {
        if !b_keys.contains(key) {
            return Some(format!("routine {key} missing from one side"));
        }
        let sym = crate::symbol::Symbol::intern(key);
        let (fa, fb) = (a.get(&sym)?, b.get(&sym)?);
        if let Some(diff) = first_code_difference(&fa.code, &fb.code) {
            return Some(format!("routine {key} {diff}"));
        }
        if let (Some(na), Some(nb)) = (&fa.compiled_fns, &fb.compiled_fns)
            && let Some(diff) = fns_difference(na, nb)
        {
            return Some(format!("in {key}: {diff}"));
        }
    }
    (a.len() != b.len())
        .then(|| format!("routine tables differ in size ({} vs {})", a.len(), b.len()))
}

/// The first class declaration plan field whose *encoding* differs, as
/// `class_decl_plans[i].field differs`. The whole-field comparison above can
/// only point at the first `Debug` difference, which an unencoded field or a
/// map's iteration order can put anywhere (#21821).
// Cost: O(n), n = size of the plans (each field encoded once per side).
fn class_plans_difference(
    a: &[crate::opcode::CompiledClassDeclPlan],
    b: &[crate::opcode::CompiledClassDeclPlan],
) -> Option<String> {
    if a.len() != b.len() {
        return Some(format!(
            "class_decl_plans differ in length ({} vs {})",
            a.len(),
            b.len()
        ));
    }
    for (i, (pa, pb)) in a.iter().zip(b).enumerate() {
        if let Some(diff) = method_decls_difference(&pa.method_decls, &pb.method_decls) {
            return Some(format!(
                "class_decl_plans[{i}] ({}).{diff}",
                pa.name.as_str()
            ));
        }
        macro_rules! fields {
            ($($field:ident),* $(,)?) => {
                $(
                    let enc = |p: &crate::opcode::CompiledClassDeclPlan| {
                        crate::precomp_codec::encode(&p.$field).ok()
                    };
                    if enc(pa) != enc(pb) {
                        return Some(format!(
                            "class_decl_plans[{i}] ({}).{} differs",
                            pa.name.as_str(),
                            stringify!($field)
                        ));
                    }
                )*
            };
        }
        fields!(
            name,
            name_is_prequalified,
            name_chunk,
            parents,
            class_is_rw,
            is_hidden,
            is_lexical,
            hidden_parents,
            does_parents,
            body_parents,
            repr,
            is_native,
            is_grammar,
            export_tags,
            declarator,
            parent_spellings,
            source_compound_name,
            language_version,
            custom_traits,
            pass,
            decl_id,
            is_stub,
            trusts,
            own_attribute_names,
            attr_decls,
            method_name_chunks,
            method_decls,
            method_outer_lexical_slots,
            body_bind_source_slots,
            declared_static_names,
            nested_decl_names,
            parent_arg_chunks,
            body_plan,
        );
    }
    None
}

/// [`class_plans_difference`] for a plan's method declarations.
// Cost: O(n), n = size of the declarations.
fn method_decls_difference(
    a: &[crate::opcode::CompiledMethodDecl],
    b: &[crate::opcode::CompiledMethodDecl],
) -> Option<String> {
    if a.len() != b.len() {
        return Some(format!(
            "method_decls differ in length ({} vs {})",
            a.len(),
            b.len()
        ));
    }
    for (i, (ma, mb)) in a.iter().zip(b).enumerate() {
        macro_rules! fields {
            ($wrap:expr; $($field:ident),* $(,)?) => {
                $(
                    let enc = |m: &crate::opcode::CompiledMethodDecl| $wrap(&m.$field);
                    if enc(ma) != enc(mb) {
                        return Some(format!(
                            "method_decls[{i}] ({}).{} differs",
                            ma.name.as_str(),
                            stringify!($field)
                        ));
                    }
                )*
            };
        }
        if ma.param_defs.len() != mb.param_defs.len() {
            let names = |m: &crate::opcode::CompiledMethodDecl| {
                m.param_defs
                    .iter()
                    .map(|p| p.name.clone())
                    .collect::<Vec<_>>()
            };
            return Some(format!(
                "method_decls[{i}] ({}).param_defs: {:?} != {:?}",
                ma.name.as_str(),
                names(ma),
                names(mb)
            ));
        }
        for (j, (pa, pb)) in ma.param_defs.iter().zip(&mb.param_defs).enumerate() {
            if let Some(diff) = param_chunks_difference(pa, pb) {
                return Some(format!(
                    "method_decls[{i}] ({}).param_defs[{j}] ({}) {diff}",
                    ma.name.as_str(),
                    pa.name
                ));
            }
        }
        fields!(
            |v| crate::precomp_codec::encode(&bincode::serde::Compat(v)).ok();
            name_expr,
            param_defs,
            body,
            handles,
            custom_traits,
        );
        fields!(
            |v| crate::precomp_codec::encode(v).ok();
            value_prototype,
            name,
            multi,
            is_rw,
            is_raw,
            is_private,
            is_our,
            is_my,
            is_submethod,
            return_type,
            is_default_candidate,
            deprecated_message,
            is_export,
            export_tags,
            is_hidden_from_backtrace,
            compiled_routine_key,
            uses_bare_positional_args,
            nested_capture_index,
        );
    }
    None
}

/// The first difference between two parameters' compiled chunks, which their
/// `Debug` renders only as `ParamCode(compiled)`.
// Cost: O(n), n = size of the chunks.
fn param_chunks_difference(a: &crate::ast::ParamDef, b: &crate::ast::ParamDef) -> Option<String> {
    macro_rules! fields {
        ($($field:ident),* $(,)?) => {
            $(
                let enc = |p: &crate::ast::ParamDef| {
                    crate::precomp_codec::encode(&bincode::serde::Compat(&p.$field)).ok()
                };
                if enc(a) != enc(b) {
                    return Some(format!("{} differs", stringify!($field)));
                }
            )*
        };
    }
    fields!(
        name,
        target,
        default,
        multi_invocant,
        required,
        named,
        named_alias,
        slurpy,
        double_slurpy,
        onearg,
        sigilless,
        type_constraint,
        type_capture,
        type_capture_smiley,
        literal_value,
        sub_signature,
        where_constraint,
        traits,
        trait_args,
        optional_marker,
        outer_sub_signature,
        code_signature,
        is_invocant,
        implicit_invocant,
        does_target,
        shape_constraints,
        block_param
    );
    // `ParamSpans` renders as a bare name, so show the spans themselves.
    let spans = |p: &crate::ast::ParamDef| {
        let s = &p.spans;
        format!(
            "param {}..{} target {}..{} type {}..{}",
            s.param.from, s.param.to, s.target.from, s.target.to, s.type_.from, s.type_.to
        )
    };
    let enc_spans = |p: &crate::ast::ParamDef| {
        crate::precomp_codec::encode(&bincode::serde::Compat(&p.spans)).ok()
    };
    if enc_spans(a) != enc_spans(b) {
        return Some(format!("spans: {} != {}", spans(a), spans(b)));
    }
    let (ca, cb) = match (a.code.get(), b.code.get()) {
        (Some(ca), Some(cb)) => (ca, cb),
        (None, None) => return None,
        _ => return Some("code: filled on one side only".to_string()),
    };
    for (label, xa, xb) in [
        (
            "where_chunk",
            ca.where_chunk.as_ref(),
            cb.where_chunk.as_ref(),
        ),
        (
            "default_chunk",
            ca.default_chunk.as_ref(),
            cb.default_chunk.as_ref(),
        ),
    ] {
        if let (Some(xa), Some(xb)) = (xa, xb) {
            if let Some(diff) = fns_difference(&xa.fns, &xb.fns) {
                return Some(format!("{label} fns: {diff}"));
            }
            let enc =
                |x: &crate::opcode::CompiledDeclExpr| crate::precomp_codec::encode_nested(x).ok();
            if enc(xa) != enc(xb) {
                return Some(format!(
                    "{label} encodes differently (fns {} vs {} routines)",
                    xa.fns.len(),
                    xb.fns.len()
                ));
            }
        }
    }
    let enc_chunks = |c: &crate::ast::ParamChunks| crate::precomp_codec::encode_nested(c).ok();
    if enc_chunks(ca) != enc_chunks(cb) {
        return Some("chunks encode differently".to_string());
    }
    let pairs = [
        (
            "where_chunk",
            ca.where_chunk.as_ref(),
            cb.where_chunk.as_ref(),
        ),
        (
            "default_chunk",
            ca.default_chunk.as_ref(),
            cb.default_chunk.as_ref(),
        ),
    ];
    for (label, xa, xb) in pairs {
        match (xa, xb) {
            (Some(xa), Some(xb)) => {
                if let Some(diff) = first_code_difference(&xa.code, &xb.code) {
                    return Some(format!("{label} {diff}"));
                }
            }
            (None, None) => {}
            _ => return Some(format!("{label}: present on one side only")),
        }
    }
    None
}
