//! String, list and narrowing helpers behind TRIR's typed ops.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    #[inline]
    pub(super) fn bin_i(&mut self, op: fn(i64, i64) -> i64) {
        let r = self.ipop();
        let l = self.ipop();
        self.trir.ns.push(op(l, r));
    }

    #[inline]
    pub(super) fn cmp_i(&mut self, p: fn(i64, i64) -> bool) {
        let r = self.ipop();
        let l = self.ipop();
        self.trir.ns.push(p(l, r) as i64);
    }

    #[inline]
    pub(super) fn bin_n(&mut self, op: fn(f64, f64) -> f64) {
        let r = f64::from_bits(self.ipop() as u64);
        let l = f64::from_bits(self.ipop() as u64);
        self.trir.ns.push(op(l, r).to_bits() as i64);
    }

    #[inline]
    pub(super) fn cmp_n(&mut self, p: fn(f64, f64) -> bool) {
        let r = f64::from_bits(self.ipop() as u64);
        let l = f64::from_bits(self.ipop() as u64);
        self.trir.ns.push(p(l, r) as i64);
    }

    /// The untyped path's check for a value stored into a native integer
    /// variable (`vm_misc_typecheck.rs`'s native-int arm), for a value that
    /// is not already an `Int`.
    pub(super) fn trir_narrow_store(
        &mut self,
        type_name: &str,
        v: Value,
    ) -> Result<i64, RuntimeError> {
        if v.is_nil() {
            return Err(RuntimeError::new(format!(
                "Cannot unbox a type object (Nil) to {type_name}."
            )));
        }
        self.stack.push(v);
        let checked = self
            .validate_native_int_assignment(type_name, &self.stack[self.stack.len() - 1].clone());
        let v = self.stack.pop().unwrap_or(Value::NIL);
        checked?;
        Ok(v.as_int().unwrap_or_else(|| crate::runtime::to_int(&v)))
    }

    /// Element `idx` of a list, exactly as `runtime/nqp_ops.rs`'s own
    /// `atpos_i` reads it: 0 both past the end and for a target with no
    /// elements at all.
    /// `nqp::ordat`'s answer: the same routine the untyped op runs
    /// (`builtins::str_prim`, ADR-0117).
    pub(super) fn trir_ord_at(src: &Value, pos: i64) -> i64 {
        crate::builtins::str_prim::nqp_ordat(src, pos)
    }

    /// [`Self::trir_ord_at`], taking the grapheme index from `memo` when
    /// `src` is the string it holds, and remembering `src`'s otherwise.
    //
    // The identity hit is inlined into the op arms: a scanner calls this once
    // per character, and the out-of-line call's prologue and epilogue were a
    // third of a hit (#8673).
    // Cost: O(1) on a memo hit, plus `char_at`.
    #[inline(always)]
    pub(super) fn trir_ord_at_memo(memo: &mut super::frame::StrMemo, src: &Value, pos: i64) -> i64 {
        // A hit by identity: `src` is the very body the memo holds. One
        // pointer compare, where reading either side's text matches on the
        // body's representation first.
        if let (Some((s, idx)), Some(body)) = (memo.as_ref(), src.as_str_body())
            && std::ptr::eq(std::sync::Arc::as_ptr(s), body)
        {
            return crate::builtins::str_prim::ordat_in(s.as_str(), idx, pos);
        }
        Self::trir_ord_at_memo_miss(memo, src, pos)
    }

    /// [`Self::trir_ord_at_memo`] past its identity hit.
    // Cost: O(1) on a text-address hit, plus `char_at`; O(n) to index a new
    // string, n = its bytes.
    #[inline(never)]
    fn trir_ord_at_memo_miss(memo: &mut super::frame::StrMemo, src: &Value, pos: i64) -> i64 {
        // A hit by the text's address: the memo's string and `src` read the
        // same buffer, so the index describes it. A tag probe, where `view()`
        // decodes through the out-of-line kind match and bumps the refcount.
        if let (Some((s, idx)), Some(text)) = (memo.as_ref(), src.as_str()) {
            let held: &str = s.as_str();
            if std::ptr::eq(held.as_ptr(), text.as_ptr()) && held.len() == text.len() {
                return crate::builtins::str_prim::ordat_in(held, idx, pos);
            }
        }
        let ValueView::Str(arc) = src.view() else {
            return Self::trir_ord_at(src, pos);
        };
        if let Some((s, idx)) = memo.as_ref()
            && std::sync::Arc::ptr_eq(s, &arc)
        {
            return crate::builtins::str_prim::ordat_in(s.as_str(), idx, pos);
        }
        let (s, idx) = crate::builtins::grapheme_index::str_and_index(src);
        let cp = crate::builtins::str_prim::ordat_in(s.as_str(), &idx, pos);
        *memo = Some((s, idx));
        cp
    }

    /// `nqp::chars`'s answer, in graphemes.
    pub(super) fn trir_chars_len(src: &Value) -> i64 {
        crate::builtins::str_prim::chars(src) as i64
    }

    /// Run `f` over `src`'s text and grapheme index. When `src` is the very
    /// string the frame's memo holds (the text a scanner reads over and over,
    /// which `nqp::ordat` already put there), the memo's index is used;
    /// otherwise the shared per-thread cache's (`with_str_index`), whose
    /// lookup is a thread-local borrow, a list probe and a refcount bump.
    // Cost: O(1) on a memo hit, plus f.
    #[inline]
    pub(super) fn trir_with_text<R>(
        memo: &super::frame::StrMemo,
        src: &Value,
        f: impl FnOnce(&str, &crate::builtins::grapheme_index::GraphemeIndex) -> R,
    ) -> R {
        if let (Some((s, idx)), Some(body)) = (memo.as_ref(), src.as_str_body())
            && std::ptr::eq(std::sync::Arc::as_ptr(s), body)
        {
            return f(s.as_str(), idx);
        }
        crate::builtins::grapheme_index::with_str_index(src, f)
    }

    /// `nqp::substr($src, $from, $want)`'s answer.
    pub(super) fn trir_substr(
        &mut self,
        src: &Value,
        from: i64,
        want: i64,
    ) -> Result<Value, RuntimeError> {
        Self::trir_with_text(&self.trir.str_memo, src, |text, idx| {
            crate::builtins::str_prim::nqp_substr_in(text, idx, from, Some(want))
        })
    }

    /// The operand-direct string ops ([`super::TrOp::EqAtLocalC`],
    /// [`super::TrOp::IndexLocalC`], [`super::TrOp::SubstrLocal`],
    /// [`super::TrOp::FindCClassLocal`]): the bodies of their stack forms,
    /// reading the string slot and the constant needle in place, so no
    /// operand is cloned to be read (#8673).
    // Cost: as each stack form's body: O(m) for `eqat`, O((n - from) * m) for
    // `index`, O(k) for `substr`, O(d) for `findcclass`.
    pub(super) fn trir_local_str_op(
        &mut self,
        op: &super::TrOp,
        obase: usize,
        constants: &[Value],
    ) -> Result<(), RuntimeError> {
        use super::TrOp;
        use crate::builtins::str_prim::{self, Fold};
        match *op {
            TrOp::EqAtLocalC { text, needle } => {
                let pos = self.ipop();
                let t = &self.trir;
                let yes = crate::builtins::grapheme_index::with_str(
                    &constants[needle as usize],
                    |needle| {
                        Self::trir_with_text(&t.str_memo, &t.ol[obase + text as usize], |s, idx| {
                            str_prim::nqp_eqat_in(s, idx, needle, pos, Fold::Exact)
                        })
                    },
                );
                self.trir.ns.push(yes as i64);
            }
            TrOp::IndexLocalC { text, needle } => {
                let from = self.ipop();
                let t = &self.trir;
                let at = crate::builtins::grapheme_index::with_str(
                    &constants[needle as usize],
                    |needle| {
                        Self::trir_with_text(&t.str_memo, &t.ol[obase + text as usize], |s, idx| {
                            str_prim::nqp_index_in(s, idx, needle, from, Fold::Exact)
                        })
                    },
                );
                self.trir.ns.push(at);
            }
            TrOp::SubstrLocal(text) => {
                let want = self.ipop();
                let from = self.ipop();
                let t = &self.trir;
                let v =
                    Self::trir_with_text(&t.str_memo, &t.ol[obase + text as usize], |s, idx| {
                        str_prim::nqp_substr_in(s, idx, from, Some(want))
                    })?;
                self.trir.os.push(v);
            }
            TrOp::FindCClassLocal { want, text } => {
                let count = self.ipop();
                let offset = self.ipop();
                let cclass = self.ipop();
                let t = &self.trir;
                let found =
                    Self::trir_with_text(&t.str_memo, &t.ol[obase + text as usize], |s, idx| {
                        crate::builtins::cclass::nqp_find_cclass_in(
                            want, cclass, s, idx, offset, count,
                        )
                    });
                self.trir.ns.push(found);
            }
            _ => {}
        }
        Ok(())
    }

    /// `nqp::eqat($haystack, $needle, $pos)`'s answer.
    pub(super) fn trir_eqat(&mut self, haystack: &Value, needle: &Value, pos: i64) -> i64 {
        crate::builtins::grapheme_index::with_str(needle, |needle| {
            Self::trir_with_text(&self.trir.str_memo, haystack, |text, idx| {
                crate::builtins::str_prim::nqp_eqat_in(
                    text,
                    idx,
                    needle,
                    pos,
                    crate::builtins::str_prim::Fold::Exact,
                )
            })
        }) as i64
    }

    /// Run [`super::TrOp::ScanAtPosIRef`]: while the int list in absolute
    /// outer slot `table` does not send the codepoint of boxed slot `text` at
    /// native slot `pos` to the exit (`atpos_i` truthiness equal to `on`),
    /// advance `pos` by `c`. The read, the test and the add are those of
    /// the ops it stands for.
    // Cost: O(k), k = codepoints scanned.
    pub(super) fn trir_scan_at_pos_i(
        &mut self,
        text: usize,
        pos: usize,
        table: usize,
        on: bool,
        c: i32,
    ) -> Result<(), RuntimeError> {
        loop {
            let t = &mut self.trir;
            let cp = Self::trir_ord_at_memo(&mut t.str_memo, &t.ol[text], t.nl[pos]);
            if (Self::trir_atpos_i(&t.outers[table], cp)? != 0) == on {
                return Ok(());
            }
            t.nl[pos] = crate::runtime::nqp_native::add_i(t.nl[pos], i64::from(c));
        }
    }

    /// [`super::TrOp::FindCClassS`]: the op's own body
    /// (`cclass::nqp_find_cclass`) on its operands.
    // Cost: O(d), d = graphemes scanned.
    pub(super) fn trir_find_cclass(&mut self, want: bool) {
        let count = self.ipop();
        let offset = self.ipop();
        let cclass = self.ipop();
        let src = self.opop();
        let found = Self::trir_with_text(&self.trir.str_memo, &src, |text, idx| {
            crate::builtins::cclass::nqp_find_cclass_in(want, cclass, text, idx, offset, count)
        });
        self.trir.ns.push(found);
    }

    /// [`super::TrOp::IndexS`], [`super::TrOp::StrToCodesS`],
    /// [`super::TrOp::StrFromCodesS`] and [`super::TrOp::P6ScalarWithValueS`]:
    /// each op's own body on its operands.
    // Cost: as each body states: O((n - from) * m) for `index`, O(n + k) for
    // `strtocodes`, O(e) for `strfromcodes`, O(1) for `p6scalarwithvalue`.
    pub(super) fn trir_str_value_op(&mut self, op: &super::TrOp) -> Result<(), RuntimeError> {
        use super::TrOp;
        match op {
            TrOp::IndexS => {
                let from = self.ipop();
                let needle = self.opop();
                let haystack = self.opop();
                let at = crate::builtins::grapheme_index::with_str(&needle, |needle| {
                    Self::trir_with_text(&self.trir.str_memo, &haystack, |text, idx| {
                        crate::builtins::str_prim::nqp_index_in(
                            text,
                            idx,
                            needle,
                            from,
                            crate::builtins::str_prim::Fold::Exact,
                        )
                    })
                });
                self.trir.ns.push(at);
            }
            TrOp::StrToCodesS => {
                let target = self.opop();
                let mode = self.ipop();
                let src = self.opop();
                let v = crate::runtime::nqp_ops_text::nqp_strtocodes(&src, mode, target)?;
                self.trir.os.push(v);
            }
            TrOp::StrFromCodesS => {
                let codes = self.opop();
                let v = crate::runtime::nqp_ops_text::nqp_strfromcodes(&codes)?;
                self.trir.os.push(v);
            }
            TrOp::P6ScalarWithValueS => {
                let value = self.opop();
                let _descriptor = self.opop();
                let v = crate::runtime::nqp_ops_list::nqp_p6scalarwithvalue(value);
                self.trir.os.push(v);
            }
            _ => {}
        }
        Ok(())
    }

    /// [`super::TrOp::IsCClassS`]: the op's own body
    /// (`cclass::nqp_iscclass`) on its operands.
    // Cost: O(1) amortized for a flat string, O(STRIDE) otherwise.
    pub(super) fn trir_iscclass(&mut self) {
        let pos = self.ipop();
        let cclass = self.ipop();
        let src = self.opop();
        let yes = Self::trir_with_text(&self.trir.str_memo, &src, |text, idx| {
            crate::builtins::cclass::nqp_iscclass_in(cclass, text, idx, pos)
        });
        self.trir.ns.push(i64::from(yes));
    }

    /// `nqp::atpos_i`'s answer: the op's own body (`nqp_backing::atpos_i`).
    pub(super) fn trir_atpos_i(v: &Value, idx: i64) -> Result<i64, RuntimeError> {
        crate::runtime::nqp_backing::atpos_i(v, idx)
    }
}

/// The low `bits` bits of `v`, sign-extended when `signed`: a store into a
/// sized native integer variable.
#[inline]
pub(super) fn wrap_sized(v: i64, bits: u8, signed: bool) -> i64 {
    let shift = 64 - u32::from(bits);
    if signed {
        (v << shift) >> shift
    } else {
        ((v as u64) << shift >> shift) as i64
    }
}
