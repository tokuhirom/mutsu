//! Evaluating a parameter's signature-time expressions (ADR-0133).
//!
//! The binder, multi-candidate selection and sub-signature matching all ask
//! the same three questions of a `ParamDef` — what does its `where` clause,
//! its default, or a shape dimension evaluate to — and each answers it here.
//! The compiler precompiled the expression into the parameter's `ParamCode`
//! when it compiled the owning routine, so answering runs that chunk. A
//! `ParamDef` synthesized at runtime (introspection, `.assuming`) is compiled
//! the first time one of its expressions is asked for
//! (`Interpreter::param_chunks`).
use super::*;

impl Interpreter {
    /// The value of `pd`'s `where` clause, before the caller's truthiness or
    /// smartmatch test: the result of a `where { … }` block, or the clause's
    /// own value (`where 1..5` yields the Range). A one-argument WhateverCode
    /// (`where * > 0`) is answered inline, as a Bool. The caller has already
    /// bound `$_`, the parameter and any placeholders in the env.
    ///
    /// `record_free_var_writes` is
    /// [`Interpreter::eval_precompiled_block_value`]'s flag: a clause
    /// that assigns a caller lexical (`where { $t ~= 'a' }`) has the write
    /// carried back to the caller's slot.
    ///
    /// An error if `pd` has no `where` clause; every caller checks first.
    // Cost: O(1) beyond running the clause itself (a precompiled chunk).
    pub(crate) fn eval_param_where_value(
        &mut self,
        pd: &ParamDef,
        record_free_var_writes: bool,
    ) -> Result<Value, RuntimeError> {
        let Some((chunks, chunk)) = self
            .param_chunks(pd)
            .and_then(|chunks| Some((chunks, chunks.where_chunk.as_ref()?)))
        else {
            return Err(missing_chunk(pd, "where clause"));
        };
        if !chunks.where_inline_predicate {
            // A routine's result may be a read-only `Scalar`.
            return self
                .eval_param_chunk(chunk, record_free_var_writes)
                .map(Value::into_deref);
        }
        // A WhateverCode body is one expression over `$_` that declares
        // nothing; unless it assigns a free variable (whose write the
        // carrier would record for the caller), none of the carrier's
        // scope bookkeeping has anything to undo, so run it lean — the
        // way a subset's inline predicate runs.
        let value = if chunk.code.free_var_writes.is_empty() {
            self.eval_precompiled_block_fast(&chunk.code, &chunk.fns)
        } else {
            self.eval_precompiled_block_value(chunk, record_free_var_writes)
        };
        // The chunk is the WhateverCode's body, so its value IS the
        // verdict. Answer with a Bool, which every caller's smartmatch
        // passes through unchanged. A comparison that answers a Failure
        // rejects the value (`where * < 100` with `"abc"`); an exception the
        // body throws leaves the call, as one from a block does. A control
        // signal is a non-match.
        match value.and_then(|v| self.eval_truthy_result(&v)) {
            Ok(holds) => Ok(Value::truth(holds)),
            Err(e) if e.control.is_some() => Ok(Value::FALSE),
            Err(e) => Err(e),
        }
    }

    /// The value of `pd`'s default expression `default_expr` (which is
    /// `pd.default`), in whatever scope the caller has prepared.
    // Cost: O(1) beyond running the default itself (a precompiled chunk).
    pub(crate) fn eval_param_default_expr(
        &mut self,
        pd: &ParamDef,
        default_expr: &Expr,
    ) -> Result<Value, RuntimeError> {
        if let Some(value) =
            crate::opcode::CompiledFunction::constant_default_value(default_expr)
        {
            return Ok(value);
        }
        let chunks = self.param_chunks(pd);
        for &sym in chunks.map_or(&[][..], |c| &c.default_shares) {
            self.share_bound_param(sym);
        }
        match chunks.and_then(|c| c.default_chunk.as_ref()) {
            Some(chunk) => self.eval_param_chunk(chunk, false),
            None => Err(missing_chunk(pd, "default")),
        }
    }

    /// Put the parameter `sym`, bound in the env so far, in a cell that the
    /// closure of a later default and the routine's body share
    /// (`crate::param_code::ParamChunks::default_shares`).
    // Cost: O(1).
    pub(crate) fn share_bound_param(&mut self, sym: crate::symbol::Symbol) {
        let Some(value) = self.env.get_sym(sym) else {
            return;
        };
        if value.is_container_ref() {
            return;
        }
        let name = sym.as_str();
        let cell = value.clone().into_container_ref();
        self.register_container_cell_constraint_for_name(&cell, name);
        self.mark_fresh_cell_declared_untyped(&cell, name);
        crate::value::name_container_cell(&cell, name);
        self.env.insert_sym(sym, cell);
    }

    /// [`Self::eval_param_default_scoped`] for a readonly parameter's default
    /// that does not name the parameter
    /// (`crate::param_code::DefaultRun::Simple`).
    // Cost: O(1) beyond running the default itself (a precompiled chunk).
    pub(crate) fn eval_param_simple_default(
        &mut self,
        pd: &ParamDef,
    ) -> Result<Value, RuntimeError> {
        let Some(chunk) = self.param_chunks(pd).and_then(|c| c.default_chunk.as_ref()) else {
            return Err(missing_chunk(pd, "default"));
        };
        let value =
            crate::env::with_static_links_honoured(|| self.eval_param_chunk(chunk, false))?;
        if value.is_proxy_value() {
            return self.auto_fetch_proxy(&value);
        }
        Ok(value)
    }

    /// The value of a `where` clause's or a default's `chunk`, with the
    /// caller's topic kept. The rest of a carrier block's scope is opened
    /// only for a chunk that needs one.
    // Cost: O(1) beyond running the chunk.
    fn eval_param_chunk(
        &mut self,
        chunk: &crate::opcode::CompiledDeclExpr,
        record_free_var_writes: bool,
    ) -> Result<Value, RuntimeError> {
        // An error or a warning in the expression is reported on the line of
        // the declaration, and the binding goes on at the call's line (#24260).
        let call_line = self.cur_source_line;
        if let Some(line) = chunk.code.line_at(0) {
            self.cur_source_line = line;
        }
        let value = self.eval_param_chunk_on_its_line(chunk, record_free_var_writes);
        self.cur_source_line = call_line;
        value
    }

    /// [`Self::eval_param_chunk`] once the current line is the chunk's.
    // Cost: O(1) beyond running the chunk.
    fn eval_param_chunk_on_its_line(
        &mut self,
        chunk: &crate::opcode::CompiledDeclExpr,
        record_free_var_writes: bool,
    ) -> Result<Value, RuntimeError> {
        if !chunk.opens_no_scope() && !chunk.only_makes_closure() {
            return self.eval_precompiled_block_value(chunk, record_free_var_writes);
        }
        // The chunk leaves its value in the topic.
        let topic = crate::symbol::wk::topic();
        let saved = self.env.get_sym(topic).cloned();
        let value = self.eval_precompiled_block_fast(&chunk.code, &chunk.fns);
        if value.as_ref().is_ok_and(|value| self.topic_is_cell(value)) {
            return value;
        }
        match saved {
            Some(saved) => {
                self.env.insert_sym(topic, saved);
            }
            None => {
                self.env.remove_sym(topic);
            }
        }
        value
    }

    /// Whether `cell`, which a default gave, is the container the topic is now
    /// held in (`$t is raw = $_`): the topic then stays in it.
    // Cost: O(1).
    pub(super) fn topic_is_cell(&self, cell: &Value) -> bool {
        matches!(
            (cell.view(), self.env.get_sym(crate::symbol::wk::topic()).map(Value::view)),
            (ValueView::ContainerRef(cell), Some(ValueView::ContainerRef(topic)))
                if crate::gc::Gc::ptr_eq(&cell, &topic)
        )
    }

    /// The value of `pd`'s shape dimension `index`, an expression other than
    /// a `*`.
    // Cost: O(1) beyond running the dimension expression (a precompiled chunk).
    pub(crate) fn eval_param_shape_dim(
        &mut self,
        pd: &ParamDef,
        index: usize,
    ) -> Result<Value, RuntimeError> {
        let chunk = self
            .param_chunks(pd)
            .and_then(|c| c.shape_chunks.get(index))
            .and_then(Option::as_ref);
        match chunk {
            Some(chunk) => self.eval_precompiled_block_value(chunk, false),
            None => Err(missing_chunk(pd, "shape")),
        }
    }
}

/// The error for a parameter whose cell was filled before its `what` was
/// given: whoever changes a parameter's expressions gives it a fresh cell.
#[cold]
fn missing_chunk(pd: &ParamDef, what: &str) -> RuntimeError {
    RuntimeError::new(format!(
        "internal error: the {what} of parameter '{}' was not compiled",
        pd.name
    ))
}
