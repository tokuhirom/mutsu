//! The code of an inlined call (`vm_spec_native_inline`, ADR-22989 N4): the
//! callee's ops over the caller's operands.
//!
//! The caller's operands (the receiver and the arguments) stay on the
//! caller's list until the callee has its result: a check that fails drops
//! what the callee holds and goes to the call's own `slow` block, which finds
//! them there. A callee's `my` holds only a value that owns nothing.

use super::vm_spec_body::{SOp, SpecBody};
use super::vm_spec_native_build::{Flow, emit_op};
use super::vm_spec_native_inline::{
    InlineSite, plain_result, spec_native_accessor, spec_native_inline_accessor,
    spec_native_inline_arg, spec_native_inline_attr, spec_native_inline_enter,
    spec_native_inline_miss, spec_native_inline_result, spec_native_inline_store,
};
use super::vm_spec_native_ops::Emit;
use super::vm_spec_native_words::Word;
use super::*;
use crate::opcode::spec_profile as sp;
use cranelift_codegen::ir::{Block, BlockArg, InstBuilder, Value as ClValue, types};
use cranelift_frontend::{FunctionBuilder, Variable};

/// The parts of one inlined call its ops use.
struct Callee<'a> {
    e: &'a Emit,
    spec: &'a SpecBody,
    body: &'a CompiledCode,
    /// The site's address, as an operand of the helpers.
    site: ClValue,
    /// The receiver's word, which the caller's list owns.
    target: ClValue,
    /// The arguments, which the caller's list owns.
    args: Vec<Word>,
    /// The `my` variables.
    locals: Vec<Variable>,
    /// Per op, and for the end, the block a jump enters it by, once one does.
    blocks: Vec<Option<Block>>,
    /// The attribute the callee stores into and its new value, once it did:
    /// the store is made at the callee's end.
    stored: Option<(u32, Word)>,
    /// Takes the result's word.
    done: Block,
}

/// The block arguments of `held`, bottom first.
fn block_args(b: &mut FunctionBuilder, held: &[Word]) -> Vec<BlockArg> {
    held.iter().map(|x| Emit::bits(b, *x).into()).collect()
}

impl Callee<'_> {
    /// The block of op `t`, entered with `held` operands; `None` when another
    /// jump enters it with a different number.
    fn enter(&mut self, b: &mut FunctionBuilder, t: usize, held: usize) -> Option<Block> {
        let block = match self.blocks.get_mut(t)? {
            Some(block) => *block,
            none => {
                let block = b.create_block();
                for _ in 0..held {
                    b.append_block_param(block, types::I64);
                }
                *none = Some(block);
                block
            }
        };
        (b.block_params(block).len() == held).then_some(block)
    }

    /// Hand `x` over as the result, dropping what is left in `held`.
    fn ret(&self, b: &mut FunctionBuilder, held: &[Word], x: Word) {
        for h in held {
            self.e.drop_word(b, *h);
        }
        let word = Emit::bits(b, x);
        b.ins().jump(self.done, &[word.into()]);
    }

    /// An argument, as the callee's parameter holds it.
    fn argument(&self, b: &mut FunctionBuilder, i: u16) -> Option<Word> {
        let x = *self.args.get(usize::from(i))?;
        Some(self.e.dup(b, x))
    }

    /// Emit op `pc` over `held`, going to `slow` where a check fails.
    fn op(
        &mut self,
        b: &mut FunctionBuilder,
        pc: usize,
        (held, slow): (&mut Vec<Word>, Block),
    ) -> Option<Flow> {
        let e = self.e;
        let mf = |held: &[Word]| held.len();
        match self.spec.ops[pc] {
            SOp::Param(i) => held.push(self.argument(b, i)?),
            SOp::ParamCell(i) => {
                let x = self.argument(b, i)?;
                held.push(e.param_cell(b, x));
            }
            SOp::Attr(idx) if self.stored.is_some_and(|(at, _)| at == idx) => {
                let (_, x) = self.stored?;
                held.push(e.dup(b, x));
            }
            SOp::AttrStore(idx) => self.stored = Some((idx, held.pop()?)),
            SOp::SelfValue => held.push(e.dup(b, Word::Any(self.target))),
            SOp::Attr(idx) => {
                let idx = b.ins().iconst(types::I32, i64::from(idx));
                let word = e.call_read(
                    b,
                    (e.reads.site_op, spec_native_inline_attr as *const ()),
                    &[e.ctxp, self.site, self.target, idx],
                );
                Emit::guard(b, word, slow);
                held.push(Word::Any(word));
            }
            SOp::Accessor(..) => {
                let x = *held.last()?;
                let target = Emit::bits(b, x);
                let at = b.ins().iconst(types::I32, pc as i64);
                let word = e.call_read(
                    b,
                    (e.reads.site_op, spec_native_inline_accessor as *const ()),
                    &[e.ctxp, self.site, target, at],
                );
                Emit::guard(b, word, slow);
                held.pop();
                e.drop_word(b, x);
                held.push(Word::Any(word));
            }
            SOp::LocalGet(k) => {
                let word = b.use_var(*self.locals.get(usize::from(k))?);
                held.push(Word::Free(word));
            }
            SOp::LocalSet(k) => {
                let x = *held.last()?;
                let word = Emit::bits(b, x);
                e.plain_word(b, x, slow);
                b.def_var(*self.locals.get(usize::from(k))?, word);
                held.pop();
            }
            SOp::Ret => {
                let x = held.pop()?;
                self.ret(b, held, x);
                return Some(Flow::Ends);
            }
            SOp::Jump(t) => {
                let to = self.enter(b, usize::from(t), mf(held))?;
                let args = block_args(b, held);
                b.ins().jump(to, &args);
                return Some(Flow::Ends);
            }
            // The branch pops its operand.
            SOp::JumpIfFalse(t) => {
                let c = Emit::truth(b, held.pop()?, slow);
                let to = self.enter(b, usize::from(t), mf(held))?;
                let next = b.create_block();
                let args = block_args(b, held);
                b.ins().brif(c, next, &[], to, &args);
                b.switch_to_block(next);
            }
            // It keeps its operand.
            SOp::JumpIfTrue(t) => {
                let c = Emit::truth(b, *held.last()?, slow);
                let to = self.enter(b, usize::from(t), mf(held))?;
                let next = b.create_block();
                let args = block_args(b, held);
                b.ins().brif(c, to, &args, next, &[]);
                b.switch_to_block(next);
            }
            // The rest works on the operands alone, as in any body.
            op => {
                return emit_op(
                    e,
                    b,
                    (self.spec, self.body),
                    op,
                    (held, slow),
                    (slow, &|_| slow),
                );
            }
        }
        Some(Flow::On(1))
    }
}

/// Emit the call of `site` over `held`, whose top operands are its receiver
/// and arguments, and leave its result in their place. A failed check goes to
/// `slow` with `held` as it was. `None`: a shape this does not emit; the
/// function being built is not usable.
// Cost: O(n) Cranelift work, n = the callee's ops.
pub(super) fn emit_inline_call(
    e: &Emit,
    b: &mut FunctionBuilder,
    site: &InlineSite,
    held: &mut Vec<Word>,
    slow: Block,
) -> Option<()> {
    let below = held.len().checked_sub(site.arity + 1)?;
    let (receiver, given) = held[below..].split_first()?;
    let addr = b
        .ins()
        .iconst(e.ptr, std::ptr::from_ref(site) as usize as i64);
    let target = Emit::bits(b, *receiver);
    let fail = b.create_block();
    let done = b.create_block();
    b.append_block_param(done, types::I64);

    let ok = e.call_read(
        b,
        (e.reads.site_word, spec_native_inline_enter as *const ()),
        &[e.ctxp, addr, target],
    );
    Emit::guard(b, ok, fail);
    let mut args = Vec::with_capacity(given.len());
    for (i, (x, kind)) in given.iter().zip(&site.spec.entry_tuple).enumerate() {
        args.push(match *kind {
            sp::KIND_INT => Word::Int(Emit::small_int(b, *x, fail)),
            sp::KIND_NUM => Word::Num(Emit::plain_num(b, *x, fail)),
            _ => {
                let word = Emit::bits(b, *x);
                let i = b.ins().iconst(types::I32, i as i64);
                let ok = e.call_read(
                    b,
                    (e.reads.site_op, spec_native_inline_arg as *const ()),
                    &[e.ctxp, addr, word, i],
                );
                Emit::guard(b, ok, fail);
                Word::Any(word)
            }
        });
    }
    let any = Emit::word(b, Value::package(crate::symbol::wk::any()).nanbox_bits());
    let locals = (0..site.spec.locals)
        .map(|_| {
            let var = b.declare_var(types::I64);
            b.def_var(var, any);
            var
        })
        .collect();
    let count = site.spec.ops.len();
    let mut callee = Callee {
        e,
        spec: &site.spec,
        body: site.body()?,
        site: addr,
        target,
        args,
        locals,
        blocks: vec![None; count + 1],
        stored: None,
        done,
    };

    // The operands of the callee where the code now stands; `None` where it
    // cannot get to from the op before.
    let mut words: Option<Vec<Word>> = Some(Vec::new());
    let mut slows: Vec<(Block, Vec<Word>)> = Vec::new();
    let mut i = 0;
    while i <= count {
        if callee.blocks[i].is_some() {
            if let Some(now) = words.take() {
                let blk = callee.enter(b, i, now.len())?;
                let args = block_args(b, &now);
                b.ins().jump(blk, &args);
            }
            let blk = callee.blocks[i]?;
            b.switch_to_block(blk);
            words = Some(b.block_params(blk).iter().map(|p| Word::Any(*p)).collect());
        }
        if i == count {
            break;
        }
        let Some(now) = words.as_mut() else {
            i += 1;
            continue;
        };
        let op_slow = b.create_block();
        // (It owns the value of its store too.)
        let mut holds = now.clone();
        holds.extend(callee.stored.map(|(_, x)| x));
        slows.push((op_slow, holds));
        match callee.op(b, i, (now, op_slow))? {
            Flow::On(n) => i += n,
            Flow::Ends => {
                words = None;
                i += 1;
            }
        }
    }
    // Off the end: the last value is the result.
    if let Some(mut now) = words.take() {
        let x = now.pop()?;
        callee.ret(b, &now, x);
    }
    for (block, now) in slows {
        b.switch_to_block(block);
        for x in now {
            e.drop_word(b, x);
        }
        b.ins().jump(fail, &[]);
    }
    b.switch_to_block(fail);
    e.call_read(
        b,
        (e.reads.copy, spec_native_inline_miss as *const ()),
        &[addr],
    );
    b.ins().jump(slow, &[]);

    b.switch_to_block(done);
    let word = b.block_params(done)[0];
    let result = b.create_block();
    b.append_block_param(result, types::I64);
    let checked = b.create_block();
    // A result the return check refuses leaves the store unmade.
    let refused = b.create_block();
    let stored = callee.stored;
    if plain_result(&site.spec) {
        let free = Emit::is_free(b, word);
        b.ins().brif(free, result, &[word.into()], checked, &[]);
    } else {
        b.ins().jump(checked, &[]);
    }
    b.switch_to_block(checked);
    let got = e.call_read(
        b,
        (e.reads.site_words, spec_native_inline_result as *const ()),
        &[e.ctxp, addr, target, word],
    );
    b.ins().brif(got, result, &[got.into()], refused, &[]);
    b.switch_to_block(refused);
    if let Some((_, x)) = stored {
        e.drop_word(b, x);
    }
    b.ins().jump(fail, &[]);
    b.switch_to_block(result);
    let got = b.block_params(result)[0];
    if let Some((idx, x)) = stored {
        let x = Emit::bits(b, x);
        let idx = b.ins().iconst(types::I32, i64::from(idx));
        let made = e.call_read(
            b,
            (e.reads.site_store, spec_native_inline_store as *const ()),
            &[e.ctxp, addr, target, x, idx],
        );
        let unmade = b.create_block();
        let on = b.create_block();
        b.ins().brif(made, on, &[], unmade, &[]);
        b.switch_to_block(unmade);
        e.drop_word(b, Word::Any(got));
        b.ins().jump(fail, &[]);
        b.switch_to_block(on);
    }
    for x in held.drain(below..) {
        e.drop_word(b, x);
    }
    held.push(Word::Any(got));
    Some(())
}

impl Emit {
    /// `Accessor` at op `pc` of the body: the top operand's generated
    /// accessor, or `slow`.
    pub(super) fn accessor(
        &self,
        b: &mut FunctionBuilder,
        pc: usize,
        held: &mut Vec<Word>,
        slow: Block,
    ) -> Option<()> {
        let x = *held.last()?;
        let target = Self::bits(b, x);
        let at = b.ins().iconst(types::I32, pc as i64);
        let word = self.call_read(
            b,
            (self.reads.word_op, spec_native_accessor as *const ()),
            &[self.ctxp, target, at],
        );
        Self::guard(b, word, slow);
        held.pop();
        self.drop_word(b, x);
        held.push(Word::Any(word));
        Some(())
    }

    /// The Int of `x` when it is a small Int, else `slow`.
    fn small_int(b: &mut FunctionBuilder, x: Word, slow: Block) -> ClValue {
        if let Word::Int(i) = x {
            return i;
        }
        let word = Self::bits(b, x);
        let ok = Self::is_int(b, word);
        Self::guard(b, ok, slow);
        Self::sx48(b, word)
    }

    /// The `f64` of `x` when it is a Num, else `slow`.
    fn plain_num(b: &mut FunctionBuilder, x: Word, slow: Block) -> ClValue {
        if let Word::Num(f) = x {
            return f;
        }
        let word = Self::bits(b, x);
        let ok = Self::is_num(b, word);
        Self::guard(b, ok, slow);
        Self::decode_num(b, word)
    }
}
