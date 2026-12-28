//! The read of a read-modify-write on an object that serves its subscripts
//! itself (`$o<k> += 1`, #24823): rakudo asks the object's `AT-KEY`/`AT-POS`
//! once, and writes the container that this call answered.

use super::*;
use crate::opcode::compound_store_sites::CompoundStore;

/// What an accessor answered to the read of a read-modify-write.
#[derive(Clone)]
pub(crate) struct ElementRead {
    /// The address of the chunk that read, and the op.
    chunk: usize,
    ip: usize,
    /// The number of call frames then.
    depth: usize,
    /// The height of the operand stack then, which tells a recursive call that
    /// has no call frame of its own.
    height: usize,
    object: Value,
    index: Value,
    answer: Value,
}

impl Interpreter {
    /// The element read at `ip` when it is a read-modify-write's and its target
    /// an object with an `AT-KEY`/`AT-POS` of its own: the accessor's answer is
    /// kept for the store. `false`, with the stack untouched, for any other.
    // Cost: O(1) unless the target is an object; then O(log s + m), s = marked
    // sites, m = classes in the MRO, plus the accessor call.
    pub(super) fn read_element_to_modify(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        is_positional: bool,
    ) -> Result<bool, RuntimeError> {
        if code.compound_store_sites.is_empty() {
            return Ok(false);
        }
        let Some(at) = self.stack.len().checked_sub(2) else {
            return Ok(false);
        };
        if !self.stack[at]
            .with_deref(|target| matches!(target.descalarize().view(), ValueView::Instance { .. }))
            || code.compound_store_at(ip) != Some(CompoundStore::Read)
            || crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(&self.stack[at + 1])
        {
            return Ok(false);
        }
        let object = self.stack[at].deref_container();
        let object = object.descalarize().clone();
        let ValueView::Instance { class_name, .. } = object.view() else {
            return Ok(false);
        };
        let accessor = if is_positional { "AT-POS" } else { "AT-KEY" };
        if !self.has_user_method_including_role(class_name.as_str(), accessor) {
            return Ok(false);
        }
        let index = self.stack[at + 1].deref_container();
        let index = if is_positional {
            self.accessor_index(index, &object)
        } else {
            index
        };
        // The operand is read again after a right side that may have written it
        // (`$o<k> += f()`): the container is the same.
        let again = code.ops[ip + 1..]
            .iter()
            .take(2)
            .any(|op| matches!(op, OpCode::ReplaceBelow(_)));
        let answer = if again {
            let Some(read) = self.element_read_of(code, ip, &object, &index) else {
                return Ok(false);
            };
            self.dispatch.element_reads[read].answer.clone()
        } else {
            self.try_compiled_method_or_interpret(object.clone(), accessor, vec![index.clone()])?
        };
        self.stack.truncate(at);
        let held = if answer.is_proxy_value() {
            self.auto_fetch_proxy(&answer)?
        } else {
            answer.deref_container()
        };
        let held = if held.is_nil() {
            self.typed_container_default(&object)
        } else {
            held
        };
        self.stack.push(held);
        if again {
            return Ok(true);
        }
        let (chunk, depth) = (std::ptr::from_ref(code) as usize, self.call_frames.len());
        // A frame that has returned stores no more, and a store that a `//=`
        // skipped leaves its read to the next run of the same op.
        self.dispatch.element_reads.retain(|read| {
            read.depth < depth
                || read.depth == depth && (read.height < at || (read.chunk, read.ip) != (chunk, ip))
        });
        self.dispatch.element_reads.push(ElementRead {
            chunk,
            ip,
            depth,
            height: at,
            object,
            index,
            answer,
        });
        Ok(true)
    }

    /// `index` as `object`'s `AT-POS` is given it: `*-1` counted from the end,
    /// and `1.5` and `"2"` as an `Int`.
    // Cost: O(1), or one `elems` call for an index of code.
    pub(super) fn accessor_index(&mut self, index: Value, object: &Value) -> Value {
        let index = if crate::vm::vm_var_assign_ops::index_has_code(&index) {
            self.resolve_whatever_index_for_target(index, Some(object))
        } else {
            index
        };
        crate::vm::vm_positional_index_key::positional_indices_as_int(index)
    }

    /// The container that the read belonging to the store at `ip` found at
    /// `object`'s `index`, once.
    // Cost: O(r), r = read-modify-writes in progress.
    pub(super) fn take_element_read(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        object: &Value,
        index: &Value,
    ) -> Option<Value> {
        let read = self.element_read_of(code, ip, object, index)?;
        Some(self.dispatch.element_reads.swap_remove(read).answer)
    }

    /// The latest read before `ip`, in this run of `code`, of `object`'s
    /// element `index`.
    // Cost: O(r), r = read-modify-writes in progress.
    fn element_read_of(
        &self,
        code: &CompiledCode,
        ip: usize,
        object: &Value,
        index: &Value,
    ) -> Option<usize> {
        let (chunk, depth) = (std::ptr::from_ref(code) as usize, self.call_frames.len());
        let ValueView::Instance { id, .. } = object.view() else {
            return None;
        };
        let index = index.deref_container();
        self.dispatch.element_reads.iter().rposition(|read| {
            read.chunk == chunk
                && read.depth == depth
                && read.ip < ip
                // The index of the store may lie below the read.
                && read.height <= self.stack.len() + 1
                && matches!(read.object.view(), ValueView::Instance { id: held, .. } if held == id)
                && read.index.descalarize() == index.descalarize()
        })
    }
}
