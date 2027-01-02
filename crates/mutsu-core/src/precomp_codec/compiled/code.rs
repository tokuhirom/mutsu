//! The codec of `CompiledCode`: every field, in declaration order (see the parent module).

use super::{
    decode_map, decode_serde, decode_set, encode_map, encode_string_set, encode_sym_set,
    encode_u32_set, require_empty,
};
use crate::opcode::CompiledCode;
use crate::precomp_codec::DecodeCtx;
use bincode::de::Decoder;
use bincode::enc::Encoder;
use bincode::error::{DecodeError, EncodeError};
use bincode::serde::Compat;
use bincode::{Decode, Encode};

impl Encode for CompiledCode {
    // Cost: O(n), n = size of the chunk.
    fn encode<E: Encoder>(&self, encoder: &mut E) -> Result<(), EncodeError> {
        let CompiledCode {
            ops,
            op_lines,
            source_file,
            package,
            emit_line,
            constants,
            const_index,
            handler_snapshot: _,
            // Compile-time only: empty in a finished chunk.
            block_shadow_ranges: _,
            // A compile-time scratch list, consumed by `compute_upvalues`.
            upvalue_index_candidates: _,
            deferred_root_syms: _,
            tail_items: _,
            var_reflected_slots: _,
            // Same: read by `compute_free_vars` only.
            assigned_decl_slots: _,
            stmt_pool,
            sub_decl_plans,
            class_decl_plans,
            role_decl_plans,
            proto_decl_plans,
            token_decl_plans,
            proto_token_plans,
            decl_plans,
            trir_call_sites,
            reduction_specs,
            locals,
            native_method_args,
            locals_sym,
            binding_descs,
            pending_declared_constraints,
            state_locals,
            our_locals,
            param_bind_names,
            scalar_bind_locals,
            param_local_slots,
            param_locals,
            readonly_code_params,
            readonly_loop_params,
            fixed_container_locals,
            // A compile-time scratch list, consumed by `compute_needs_env_sync`.
            readonly_loop_param_candidates: _,
            lex_scopes,
            closure_compiled_codes,
            compiled_fns,
            atomic_env_sync_locals,
            atomic_target_syms,
            rw_arg_env_sync_syms,
            named_arg_specs,
            closure_escapes,
            is_routine,
            lexically_in_routine,
            decl_chunk_terms,
            method_fatal_pragma,
            return_spec_capture_free,
            return_written_type,
            written_type_words,
            written_packages,
            keys_read_ahead,
            return_spec_cache: _,
            param_types_capture_free,
            param_type_cache: _,
            fatalize_calls,
            caller_topic_dynamic,
            blocks_own_match_var,
            succeed_passes_through,
            reads_topic,
            mentions_native_scalar_type_name,
            uses_routine_state,
            sets_routine_state,
            source_line,
            is_pointy_block,
            is_whatever_code,
            whatever_source,
            is_hidden_from_backtrace,
            pointy_alias_param,
            immutable_topic,
            topic_site_decided,
            topic_by_item,
            changes_mapped_array,
            visible_natives,
            declarator_doc,
            writes_topic,
            declared_in_routine,
            declared_in_role,
            in_signature,
            outer_is_unit,
            unit_mainline,
            owed_arg_masks,
            compound_store_sites,
            subscript_target_sites,
            declared_in_block,
            unit_hidden_lexicals,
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
            multi_scope_slots,
            hiding_block_slots,
            shadowed_slots,
            block_scope_protected_slots,
            my_declared_sym,
            dynamic_declared_sym,
            dynamic_toplevel_declared_sym,
            my_declared_enum_sym,
            enclosing_enum_key_syms,
            for_loop_param_syms,
            expr_declared_syms,
            free_var_syms,
            lexical_import_chains,
            enclosing_import_chain,
            enclosing_import_regions,
            enclosing_routine_decls,
            own_rewritten_routines,
            enclosing_set_decl_marks,
            eval_site_chains,
            site_hidden_imports,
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
            block_lexical_routines,
            amp_shadowed_calls,
            routine_shadowed_calls,
            lexsub_refs,
            lexsub_origins,
            code_var_upvalue_reads,
            lexical_subtree,
            inner_routine_escape,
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
            body_block_free,
            hides_held,
            writable_free_scalars,
            my_over_our,
            our_over_my,
            package_homes,
            shadowed_body_lexicals,
            self_capture_decl_locals,
            captures_own_declaration,
            outer_code_var_names,
            type_term_names,
            constants_over_terms,
            eval_scopes,
            eval_routine_scoped_names,
            eval_own_names,
            unscoped_amp_reads,
            bound_amp_reads,
            needs_cell_free_vars,
            has_calls,
            has_once,
            single_clone,
            // A run-time copy for a slot frame; never encoded.
            slot_frame_body: _,
            // Computed on first use.
            frame_needs_memo: _,
            uses_callframe,
            uses_capture,
            uses_samewith,
            needs_reflective_capture,
            static_name_lookup,
            eval_mainline_closure,
            uses_dispatcher,
            may_observe_named_slurpy,
            exposes_named_slurpy,
            reads_routine_magical,
            names_enclosing_scope,
            is_supply_block_body,
            eval_context_target_callable_id,
            supply_emitter_sym,
            upvalue_syms,
            env_only_decls,
            const_syms,
            local_attr_keys: _,
            attr_sites: _,
            bareword_sites: _,
            method_sites: _,
            sub_decl_name_index: _,
            method_site_static: _,
            native_call_sites: _,
            lex_import_sites: _,
            type_decl_sites: _,
            local_read_plain: _,
            native_int_step_slots: _,
            env_free_decl_slots: _,
            lean_anon_state_decl_names: _,
            stmt_pool_closure_len: _,
            self_declared_names_memo: _,
            borrow_call_sites: _,
            rebound_slots,
            rebound_free_names,
            outer_captures,
            numeric_operand_names,
            native_divisions,
            interp_part_names,
            free_var_rebinds,
            static_info,
            free_var_sym_set: _,
            local_sym_set: _,
            mentioned_name_set: _,
            capture_free_closure_memo: _,
            upvalue_only_closure_memo: _,
            shared_inline_plans: _,
            shape_inline_plans: _,
            named_edits: _,
            hiding_locals,
            light_closure_shape: _,
            topic_param_code: _,
            topic_element_code: _,
            topic_call_code: _,
            topic_list_code: _,
            // A twin is derived anew, never stored.
            topic_in_last_slot: _,
            task_park_shape: _,
            task_park_reach: _,
            take_reach: _,
            callee_take_reach: _,
            native_rw_map_body: _,
            container_use: _,
            capture_hidden_set: _,
            capture_probe_keys: _,
            declares_inner_routines_memo: _,
            takes_positional_args_memo: _,
            plain_decl_ops_memo: _,
            body_name_tokens: _,
            free_enum_bare_keys: _,
            smartmatch_rhs_names: _,
            regex_literal_facts: _,
            local_slot_index: _,
            op_scan_index: _,
            stmt_pool_bodies: _,
            stmt_pool_signatures: _,
            arg_source_decodes: _,
            sigilless_param_slots: _,
            #[cfg(feature = "jit")]
                jit: _,
        } = self;
        ops.encode(encoder)?;
        op_lines.encode(encoder)?;
        source_file.encode(encoder)?;
        package.encode(encoder)?;
        emit_line.encode(encoder)?;
        constants.encode(encoder)?;
        require_empty(const_index.is_empty(), "CompiledCode::const_index")?;
        Compat(stmt_pool).encode(encoder)?;
        sub_decl_plans.encode(encoder)?;
        class_decl_plans.encode(encoder)?;
        role_decl_plans.encode(encoder)?;
        proto_decl_plans.encode(encoder)?;
        token_decl_plans.encode(encoder)?;
        Compat(proto_token_plans).encode(encoder)?;
        decl_plans.encode(encoder)?;
        trir_call_sites.encode(encoder)?;
        reduction_specs.encode(encoder)?;
        locals.encode(encoder)?;
        native_method_args.encode(encoder)?;
        locals_sym.encode(encoder)?;
        binding_descs.encode(encoder)?;
        require_empty(
            pending_declared_constraints.is_empty(),
            "CompiledCode::pending_declared_constraints",
        )?;
        state_locals.encode(encoder)?;
        our_locals.encode(encoder)?;
        param_bind_names.encode(encoder)?;
        scalar_bind_locals.encode(encoder)?;
        param_local_slots.encode(encoder)?;
        encode_sym_set(param_locals, encoder)?;
        encode_sym_set(readonly_code_params, encoder)?;
        encode_sym_set(readonly_loop_params, encoder)?;
        encode_sym_set(fixed_container_locals, encoder)?;
        lex_scopes.encode(encoder)?;
        closure_compiled_codes.encode(encoder)?;
        compiled_fns.encode(encoder)?;
        atomic_env_sync_locals.encode(encoder)?;
        encode_sym_set(atomic_target_syms, encoder)?;
        encode_sym_set(rw_arg_env_sync_syms, encoder)?;
        named_arg_specs.encode(encoder)?;
        closure_escapes.encode(encoder)?;
        is_routine.encode(encoder)?;
        lexically_in_routine.encode(encoder)?;
        decl_chunk_terms.encode(encoder)?;
        method_fatal_pragma.encode(encoder)?;
        return_spec_capture_free.encode(encoder)?;
        return_written_type.encode(encoder)?;
        written_type_words.encode(encoder)?;
        written_packages.encode(encoder)?;
        keys_read_ahead.encode(encoder)?;
        param_types_capture_free.encode(encoder)?;
        fatalize_calls.encode(encoder)?;
        caller_topic_dynamic.encode(encoder)?;
        blocks_own_match_var.encode(encoder)?;
        succeed_passes_through.encode(encoder)?;
        reads_topic.encode(encoder)?;
        mentions_native_scalar_type_name.encode(encoder)?;
        uses_routine_state.encode(encoder)?;
        sets_routine_state.encode(encoder)?;
        source_line.encode(encoder)?;
        is_pointy_block.encode(encoder)?;
        is_whatever_code.encode(encoder)?;
        whatever_source.encode(encoder)?;
        is_hidden_from_backtrace.encode(encoder)?;
        pointy_alias_param.encode(encoder)?;
        immutable_topic.encode(encoder)?;
        topic_site_decided.encode(encoder)?;
        topic_by_item.encode(encoder)?;
        changes_mapped_array.encode(encoder)?;
        visible_natives.encode(encoder)?;
        Compat(declarator_doc).encode(encoder)?;
        writes_topic.encode(encoder)?;
        declared_in_routine.encode(encoder)?;
        declared_in_role.encode(encoder)?;
        in_signature.encode(encoder)?;
        outer_is_unit.encode(encoder)?;
        unit_mainline.encode(encoder)?;
        owed_arg_masks.encode(encoder)?;
        compound_store_sites.encode(encoder)?;
        subscript_target_sites.encode(encoder)?;
        declared_in_block.encode(encoder)?;
        unit_hidden_lexicals.is_some().encode(encoder)?;
        if let Some(hidden) = unit_hidden_lexicals {
            encode_sym_set(hidden, encoder)?;
        }
        reads_args_array.encode(encoder)?;
        reads_args_hash.encode(encoder)?;
        has_env_writes.encode(encoder)?;
        may_capture_outer_vars.encode(encoder)?;
        needs_env_sync.encode(encoder)?;
        state_meta_unread.encode(encoder)?;
        state_env_free.encode(encoder)?;
        env_consumer_slots.encode(encoder)?;
        dup_named_locals.encode(encoder)?;
        has_dup_named_locals.encode(encoder)?;
        encode_u32_set(multi_scope_slots, encoder)?;
        encode_u32_set(hiding_block_slots, encoder)?;
        shadowed_slots.encode(encoder)?;
        encode_map(block_scope_protected_slots, encoder)?;
        encode_sym_set(my_declared_sym, encoder)?;
        encode_sym_set(dynamic_declared_sym, encoder)?;
        encode_sym_set(dynamic_toplevel_declared_sym, encoder)?;
        encode_sym_set(my_declared_enum_sym, encoder)?;
        encode_sym_set(enclosing_enum_key_syms, encoder)?;
        encode_sym_set(for_loop_param_syms, encoder)?;
        encode_sym_set(expr_declared_syms, encoder)?;
        free_var_syms.encode(encoder)?;
        lexical_import_chains.encode(encoder)?;
        enclosing_import_chain.encode(encoder)?;
        enclosing_import_regions.encode(encoder)?;
        enclosing_routine_decls.encode(encoder)?;
        own_rewritten_routines.encode(encoder)?;
        enclosing_set_decl_marks.encode(encoder)?;
        eval_site_chains.encode(encoder)?;
        site_hidden_imports.encode(encoder)?;
        free_var_parent_slots.encode(encoder)?;
        upvalue_parent_slots.encode(encoder)?;
        outer_ref_names.encode(encoder)?;
        free_var_writes.encode(encoder)?;
        forced_free_var_syms.encode(encoder)?;
        forced_free_var_writes.encode(encoder)?;
        free_var_container_writes.encode(encoder)?;
        free_var_call_arg_syms.encode(encoder)?;
        named_sub_captures.encode(encoder)?;
        lexical_routines.encode(encoder)?;
        block_lexical_routines.encode(encoder)?;
        amp_shadowed_calls.encode(encoder)?;
        routine_shadowed_calls.encode(encoder)?;
        lexsub_refs.encode(encoder)?;
        lexsub_origins.encode(encoder)?;
        code_var_upvalue_reads.encode(encoder)?;
        lexical_subtree.encode(encoder)?;
        inner_routine_escape.encode(encoder)?;
        nested_routine_free_reads.encode(encoder)?;
        bounded_lazy_decl_plans.encode(encoder)?;
        lazy_body_env_sync_slots.encode(encoder)?;
        lazy_decl_reads.encode(encoder)?;
        nested_routine_free_writes.encode(encoder)?;
        nested_sub_written_free.encode(encoder)?;
        needs_cell_named_sub.encode(encoder)?;
        needs_cell_ref_capture_slots.encode(encoder)?;
        container_ref_capture_syms.encode(encoder)?;
        needs_cell_named_sub_free.encode(encoder)?;
        escaping_our_sub_captures.encode(encoder)?;
        needs_cell_escaping_our_sub.encode(encoder)?;
        needs_cell_escaping_our_sub_free.encode(encoder)?;
        escaping_our_env_params.encode(encoder)?;
        captured_mutated_locals.encode(encoder)?;
        needs_cell_locals.encode(encoder)?;
        needs_cell_unvouched_locals.encode(encoder)?;
        needs_cell_captured_containers.encode(encoder)?;
        needs_cell_regex.encode(encoder)?;
        authoritative_free_vars.encode(encoder)?;
        routine_scoped_free.encode(encoder)?;
        body_block_free.encode(encoder)?;
        hides_held.encode(encoder)?;
        writable_free_scalars.encode(encoder)?;
        my_over_our.encode(encoder)?;
        our_over_my.encode(encoder)?;
        package_homes.encode(encoder)?;
        shadowed_body_lexicals.encode(encoder)?;
        self_capture_decl_locals.encode(encoder)?;
        captures_own_declaration.encode(encoder)?;
        encode_string_set(outer_code_var_names, encoder)?;
        encode_string_set(type_term_names, encoder)?;
        constants_over_terms.encode(encoder)?;
        eval_scopes.encode(encoder)?;
        eval_routine_scoped_names.encode(encoder)?;
        eval_own_names.encode(encoder)?;
        unscoped_amp_reads.encode(encoder)?;
        bound_amp_reads.encode(encoder)?;
        needs_cell_free_vars.encode(encoder)?;
        has_calls.encode(encoder)?;
        has_once.encode(encoder)?;
        single_clone.encode(encoder)?;
        uses_callframe.encode(encoder)?;
        uses_capture.encode(encoder)?;
        uses_samewith.encode(encoder)?;
        needs_reflective_capture.encode(encoder)?;
        static_name_lookup.encode(encoder)?;
        eval_mainline_closure.encode(encoder)?;
        uses_dispatcher.encode(encoder)?;
        may_observe_named_slurpy.encode(encoder)?;
        exposes_named_slurpy.encode(encoder)?;
        reads_routine_magical.encode(encoder)?;
        names_enclosing_scope.encode(encoder)?;
        is_supply_block_body.encode(encoder)?;
        eval_context_target_callable_id.encode(encoder)?;
        supply_emitter_sym.encode(encoder)?;
        upvalue_syms.encode(encoder)?;
        env_only_decls.encode(encoder)?;
        const_syms.encode(encoder)?;
        rebound_slots.encode(encoder)?;
        rebound_free_names.encode(encoder)?;
        outer_captures.encode(encoder)?;
        numeric_operand_names.encode(encoder)?;
        native_divisions.encode(encoder)?;
        interp_part_names.encode(encoder)?;
        free_var_rebinds.encode(encoder)?;
        hiding_locals.encode(encoder)?;
        // The descriptor chain, innermost first (ADR-21159); its ids are kept,
        // so a decoded chunk keeps its identity.
        static_info
            .as_ref()
            .map(crate::static_code_info::StaticCodeInfo::chain)
            .unwrap_or_default()
            .encode(encoder)?;
        Ok(())
    }
}

impl Decode<DecodeCtx> for CompiledCode {
    // Cost: O(n), n = size of the chunk.
    fn decode<D: Decoder<Context = DecodeCtx>>(decoder: &mut D) -> Result<Self, DecodeError> {
        Ok(CompiledCode {
            ops: Decode::decode(decoder)?,
            op_lines: Decode::decode(decoder)?,
            source_file: Decode::decode(decoder)?,
            package: Decode::decode(decoder)?,
            emit_line: Decode::decode(decoder)?,
            constants: Decode::decode(decoder)?,
            const_index: Default::default(),
            handler_snapshot: Default::default(),
            block_shadow_ranges: Vec::new(),
            stmt_pool: decode_serde(decoder)?,
            sub_decl_plans: Decode::decode(decoder)?,
            class_decl_plans: Decode::decode(decoder)?,
            role_decl_plans: Decode::decode(decoder)?,
            proto_decl_plans: Decode::decode(decoder)?,
            token_decl_plans: Decode::decode(decoder)?,
            proto_token_plans: decode_serde(decoder)?,
            decl_plans: Decode::decode(decoder)?,
            trir_call_sites: Decode::decode(decoder)?,
            reduction_specs: Decode::decode(decoder)?,
            locals: Decode::decode(decoder)?,
            native_method_args: Decode::decode(decoder)?,
            locals_sym: Decode::decode(decoder)?,
            binding_descs: Decode::decode(decoder)?,
            pending_declared_constraints: Default::default(),
            state_locals: Decode::decode(decoder)?,
            our_locals: Decode::decode(decoder)?,
            param_bind_names: Decode::decode(decoder)?,
            scalar_bind_locals: Decode::decode(decoder)?,
            param_local_slots: Decode::decode(decoder)?,
            param_locals: decode_set(decoder)?,
            readonly_code_params: decode_set(decoder)?,
            readonly_loop_params: decode_set(decoder)?,
            fixed_container_locals: decode_set(decoder)?,
            readonly_loop_param_candidates: Vec::new(),
            lex_scopes: Decode::decode(decoder)?,
            closure_compiled_codes: Decode::decode(decoder)?,
            compiled_fns: Decode::decode(decoder)?,
            atomic_env_sync_locals: Decode::decode(decoder)?,
            atomic_target_syms: decode_set(decoder)?,
            rw_arg_env_sync_syms: decode_set(decoder)?,
            named_arg_specs: Decode::decode(decoder)?,
            closure_escapes: Decode::decode(decoder)?,
            is_routine: Decode::decode(decoder)?,
            lexically_in_routine: Decode::decode(decoder)?,
            decl_chunk_terms: Decode::decode(decoder)?,
            method_fatal_pragma: Decode::decode(decoder)?,
            return_spec_capture_free: Decode::decode(decoder)?,
            return_written_type: Decode::decode(decoder)?,
            written_type_words: Decode::decode(decoder)?,
            written_packages: Decode::decode(decoder)?,
            keys_read_ahead: Decode::decode(decoder)?,
            return_spec_cache: Default::default(),
            param_types_capture_free: Decode::decode(decoder)?,
            param_type_cache: Default::default(),
            fatalize_calls: Decode::decode(decoder)?,
            caller_topic_dynamic: Decode::decode(decoder)?,
            blocks_own_match_var: Decode::decode(decoder)?,
            succeed_passes_through: Decode::decode(decoder)?,
            reads_topic: Decode::decode(decoder)?,
            mentions_native_scalar_type_name: Decode::decode(decoder)?,
            uses_routine_state: Decode::decode(decoder)?,
            sets_routine_state: Decode::decode(decoder)?,
            source_line: Decode::decode(decoder)?,
            is_pointy_block: Decode::decode(decoder)?,
            is_whatever_code: Decode::decode(decoder)?,
            whatever_source: Decode::decode(decoder)?,
            is_hidden_from_backtrace: Decode::decode(decoder)?,
            pointy_alias_param: Decode::decode(decoder)?,
            immutable_topic: Decode::decode(decoder)?,
            topic_site_decided: Decode::decode(decoder)?,
            topic_by_item: Decode::decode(decoder)?,
            changes_mapped_array: Decode::decode(decoder)?,
            visible_natives: Decode::decode(decoder)?,
            declarator_doc: decode_serde(decoder)?,
            writes_topic: Decode::decode(decoder)?,
            declared_in_routine: Decode::decode(decoder)?,
            declared_in_role: Decode::decode(decoder)?,
            in_signature: Decode::decode(decoder)?,
            outer_is_unit: Decode::decode(decoder)?,
            unit_mainline: Decode::decode(decoder)?,
            owed_arg_masks: Decode::decode(decoder)?,
            compound_store_sites: Decode::decode(decoder)?,
            subscript_target_sites: Decode::decode(decoder)?,
            declared_in_block: Decode::decode(decoder)?,
            unit_hidden_lexicals: if bool::decode(decoder)? {
                Some(std::sync::Arc::new(decode_set(decoder)?))
            } else {
                None
            },
            reads_args_array: Decode::decode(decoder)?,
            reads_args_hash: Decode::decode(decoder)?,
            has_env_writes: Decode::decode(decoder)?,
            may_capture_outer_vars: Decode::decode(decoder)?,
            needs_env_sync: Decode::decode(decoder)?,
            state_meta_unread: Decode::decode(decoder)?,
            state_env_free: Decode::decode(decoder)?,
            env_consumer_slots: Decode::decode(decoder)?,
            dup_named_locals: Decode::decode(decoder)?,
            has_dup_named_locals: Decode::decode(decoder)?,
            multi_scope_slots: decode_set(decoder)?,
            hiding_block_slots: decode_set(decoder)?,
            shadowed_slots: Decode::decode(decoder)?,
            block_scope_protected_slots: decode_map(decoder)?,
            my_declared_sym: decode_set(decoder)?,
            dynamic_declared_sym: decode_set(decoder)?,
            dynamic_toplevel_declared_sym: decode_set(decoder)?,
            my_declared_enum_sym: decode_set(decoder)?,
            enclosing_enum_key_syms: decode_set(decoder)?,
            for_loop_param_syms: decode_set(decoder)?,
            expr_declared_syms: decode_set(decoder)?,
            free_var_syms: Decode::decode(decoder)?,
            lexical_import_chains: Decode::decode(decoder)?,
            enclosing_import_chain: Decode::decode(decoder)?,
            enclosing_import_regions: Decode::decode(decoder)?,
            enclosing_routine_decls: Decode::decode(decoder)?,
            own_rewritten_routines: Decode::decode(decoder)?,
            enclosing_set_decl_marks: Decode::decode(decoder)?,
            eval_site_chains: Decode::decode(decoder)?,
            site_hidden_imports: Decode::decode(decoder)?,
            free_var_parent_slots: Decode::decode(decoder)?,
            upvalue_parent_slots: Decode::decode(decoder)?,
            outer_ref_names: Decode::decode(decoder)?,
            free_var_writes: Decode::decode(decoder)?,
            forced_free_var_syms: Decode::decode(decoder)?,
            forced_free_var_writes: Decode::decode(decoder)?,
            free_var_container_writes: Decode::decode(decoder)?,
            free_var_call_arg_syms: Decode::decode(decoder)?,
            named_sub_captures: Decode::decode(decoder)?,
            lexical_routines: Decode::decode(decoder)?,
            block_lexical_routines: Decode::decode(decoder)?,
            amp_shadowed_calls: Decode::decode(decoder)?,
            routine_shadowed_calls: Decode::decode(decoder)?,
            lexsub_refs: Decode::decode(decoder)?,
            lexsub_origins: Decode::decode(decoder)?,
            code_var_upvalue_reads: Decode::decode(decoder)?,
            upvalue_index_candidates: Vec::new(),
            deferred_root_syms: Vec::new(),
            tail_items: Vec::new(),
            var_reflected_slots: Vec::new(),
            assigned_decl_slots: Vec::new(),
            lexical_subtree: Decode::decode(decoder)?,
            inner_routine_escape: Decode::decode(decoder)?,
            nested_routine_free_reads: Decode::decode(decoder)?,
            bounded_lazy_decl_plans: Decode::decode(decoder)?,
            lazy_body_env_sync_slots: Decode::decode(decoder)?,
            lazy_decl_reads: Decode::decode(decoder)?,
            nested_routine_free_writes: Decode::decode(decoder)?,
            nested_sub_written_free: Decode::decode(decoder)?,
            needs_cell_named_sub: Decode::decode(decoder)?,
            needs_cell_ref_capture_slots: Decode::decode(decoder)?,
            container_ref_capture_syms: Decode::decode(decoder)?,
            needs_cell_named_sub_free: Decode::decode(decoder)?,
            escaping_our_sub_captures: Decode::decode(decoder)?,
            needs_cell_escaping_our_sub: Decode::decode(decoder)?,
            needs_cell_escaping_our_sub_free: Decode::decode(decoder)?,
            escaping_our_env_params: Decode::decode(decoder)?,
            captured_mutated_locals: Decode::decode(decoder)?,
            needs_cell_locals: Decode::decode(decoder)?,
            needs_cell_unvouched_locals: Decode::decode(decoder)?,
            needs_cell_captured_containers: Decode::decode(decoder)?,
            needs_cell_regex: Decode::decode(decoder)?,
            authoritative_free_vars: Decode::decode(decoder)?,
            routine_scoped_free: Decode::decode(decoder)?,
            body_block_free: Decode::decode(decoder)?,
            hides_held: Decode::decode(decoder)?,
            writable_free_scalars: Decode::decode(decoder)?,
            my_over_our: Decode::decode(decoder)?,
            our_over_my: Decode::decode(decoder)?,
            package_homes: Decode::decode(decoder)?,
            shadowed_body_lexicals: Decode::decode(decoder)?,
            self_capture_decl_locals: Decode::decode(decoder)?,
            captures_own_declaration: Decode::decode(decoder)?,
            outer_code_var_names: decode_set(decoder)?,
            type_term_names: decode_set(decoder)?,
            constants_over_terms: Decode::decode(decoder)?,
            eval_scopes: Decode::decode(decoder)?,
            eval_routine_scoped_names: Decode::decode(decoder)?,
            eval_own_names: Decode::decode(decoder)?,
            unscoped_amp_reads: Decode::decode(decoder)?,
            bound_amp_reads: Decode::decode(decoder)?,
            needs_cell_free_vars: Decode::decode(decoder)?,
            has_calls: Decode::decode(decoder)?,
            has_once: Decode::decode(decoder)?,
            single_clone: Decode::decode(decoder)?,
            slot_frame_body: false,
            frame_needs_memo: Default::default(),
            uses_callframe: Decode::decode(decoder)?,
            uses_capture: Decode::decode(decoder)?,
            uses_samewith: Decode::decode(decoder)?,
            needs_reflective_capture: Decode::decode(decoder)?,
            static_name_lookup: Decode::decode(decoder)?,
            eval_mainline_closure: Decode::decode(decoder)?,
            uses_dispatcher: Decode::decode(decoder)?,
            may_observe_named_slurpy: Decode::decode(decoder)?,
            exposes_named_slurpy: Decode::decode(decoder)?,
            reads_routine_magical: Decode::decode(decoder)?,
            names_enclosing_scope: Decode::decode(decoder)?,
            is_supply_block_body: Decode::decode(decoder)?,
            eval_context_target_callable_id: Decode::decode(decoder)?,
            supply_emitter_sym: Decode::decode(decoder)?,
            upvalue_syms: Decode::decode(decoder)?,
            env_only_decls: Decode::decode(decoder)?,
            const_syms: Decode::decode(decoder)?,
            local_attr_keys: Default::default(),
            attr_sites: Default::default(),
            bareword_sites: Default::default(),
            method_sites: Default::default(),
            sub_decl_name_index: Default::default(),
            method_site_static: Default::default(),
            native_call_sites: Default::default(),
            lex_import_sites: Default::default(),
            type_decl_sites: Default::default(),
            local_read_plain: Default::default(),
            native_int_step_slots: Default::default(),
            env_free_decl_slots: Default::default(),
            lean_anon_state_decl_names: Default::default(),
            stmt_pool_closure_len: Default::default(),
            self_declared_names_memo: Default::default(),
            borrow_call_sites: Default::default(),
            rebound_slots: Decode::decode(decoder)?,
            rebound_free_names: Decode::decode(decoder)?,
            outer_captures: Decode::decode(decoder)?,
            numeric_operand_names: Decode::decode(decoder)?,
            native_divisions: Decode::decode(decoder)?,
            interp_part_names: Decode::decode(decoder)?,
            free_var_rebinds: Decode::decode(decoder)?,
            hiding_locals: Decode::decode(decoder)?,
            static_info: crate::static_code_info::StaticCodeInfo::from_chain(&<Vec<
                crate::static_code_info::StaticCodeLink,
            > as Decode<
                DecodeCtx,
            >>::decode(
                decoder
            )?),
            free_var_sym_set: Default::default(),
            local_sym_set: Default::default(),
            mentioned_name_set: Default::default(),
            capture_free_closure_memo: Default::default(),
            upvalue_only_closure_memo: Default::default(),
            shared_inline_plans: Default::default(),
            shape_inline_plans: Default::default(),
            named_edits: Default::default(),
            light_closure_shape: Default::default(),
            topic_param_code: Default::default(),
            topic_element_code: Default::default(),
            topic_call_code: Default::default(),
            topic_list_code: Default::default(),
            topic_in_last_slot: false,
            task_park_shape: Default::default(),
            task_park_reach: Default::default(),
            take_reach: Default::default(),
            callee_take_reach: Default::default(),
            native_rw_map_body: Default::default(),
            container_use: Default::default(),
            capture_hidden_set: Default::default(),
            capture_probe_keys: Default::default(),
            declares_inner_routines_memo: Default::default(),
            takes_positional_args_memo: Default::default(),
            plain_decl_ops_memo: Default::default(),
            body_name_tokens: Default::default(),
            free_enum_bare_keys: Default::default(),
            smartmatch_rhs_names: Default::default(),
            regex_literal_facts: Default::default(),
            local_slot_index: Default::default(),
            op_scan_index: Default::default(),
            stmt_pool_bodies: Default::default(),
            stmt_pool_signatures: Default::default(),
            arg_source_decodes: Default::default(),
            sigilless_param_slots: Default::default(),
            #[cfg(feature = "jit")]
            jit: Default::default(),
        })
    }
}
bincode::impl_borrow_decode_with_context!(CompiledCode, DecodeCtx);
