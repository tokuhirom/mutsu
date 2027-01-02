//! The executor of `vm_spec_body_typed`'s ops (ADR-22739 S3): typed `my`
//! checks, bare-type smartmatches, `@!a.elems`, `.abs`/`.isNaN` and the
//! read of `$x OP= e`.
//!
//! A type check or type test whose answer the value's kind fixes
//! (`kind_fixes_type_check`) is remembered per op: the next value of that
//! kind takes the remembered answer without asking the type system. The
//! body is dropped with its plan on any type-registry write, so a type
//! name keeps meaning what it meant when the memo was filled.

use super::vm_method_kernel_value::KV;
use super::vm_spec_body::{MAX_SPEC_LOCALS, SOp, kind_fixes_type_check};
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::*;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// A filled memo word: this bit, the kind, then the answer bit.
const MEMO_FILLED: u64 = 1 << 63;

/// The remembered answer of `memo` for a value of kind `kind`.
// Cost: O(1).
fn memo_answer(memo: &AtomicU64, kind: u32) -> Option<bool> {
    let w = memo.load(Relaxed);
    (w & MEMO_FILLED != 0 && (w >> 1) as u32 == kind).then_some(w & 1 == 1)
}

// Cost: O(1).
fn remember(memo: &AtomicU64, kind: u32, answer: bool) {
    memo.store(memo_word(kind, answer), Relaxed);
}

/// The memo word that remembers `answer` for kind `kind`.
// Cost: O(1).
pub(super) const fn memo_word(kind: u32, answer: bool) -> u64 {
    MEMO_FILLED | ((kind as u64) << 1) | answer as u64
}

impl Interpreter {
    /// Run `op`, one of `vm_spec_body_typed`'s ops; `None` when the value is
    /// not one the op answers (the frame runs it).
    // Cost: O(1) on a memo hit; a miss asks the type system once.
    pub(super) fn spec_typed_step(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        stack: &mut SpecStack,
        locals: &mut [Value; MAX_SPEC_LOCALS],
    ) -> Option<()> {
        let body = run.body;
        match op {
            SOp::TypeCheck { tc, memo } => {
                let v = stack.peek(0)?.clone();
                let kind = crate::opcode::spec_profile::observed_kind(&v);
                if !kind_fixes_type_check(kind) {
                    return None;
                }
                let memo = run.spec.kind_memos.get(usize::from(memo))?;
                let ok = match memo_answer(memo, kind) {
                    Some(ok) => ok,
                    None => {
                        let text = body.constants.get(tc as usize)?.as_str()?;
                        // (No memo: its kind does not tell whether it fits.)
                        if super::vm_spec_body_typed::is_uint(text) {
                            return self.spec_uint_check(&v).then_some(());
                        }
                        if !self.spec_plain_builtin_constraint(text)
                            && !self.spec_plain_class_constraint(text)
                        {
                            return None;
                        }
                        // An `int` takes the 64-bit integers only, which an
                        // `Int` past them does not tell by its type.
                        let native = crate::runtime::native_types::is_native_int_type(
                            text.split(':').next()?,
                        );
                        let ok =
                            !(native && v.as_int().is_none()) && self.type_matches_value(text, &v);
                        remember(memo, kind, ok);
                        ok
                    }
                };
                // A failed check is the frame's to report.
                if !ok {
                    return None;
                }
            }
            SOp::TypeMatch { at, negate, memo } => {
                // An element read may hand out its container.
                let left = stack.peek(0)?.deref_container();
                let left = match left.view() {
                    ValueView::Scalar(inner) => inner.clone(),
                    _ => left.clone(),
                };
                let kind = crate::opcode::spec_profile::observed_kind(&left);
                if !kind_fixes_type_check(kind) {
                    // `%h.values.any ~~ T`: each element's own test.
                    let m = if matches!(left.view(), ValueView::Junction { .. }) {
                        self.spec_junction_type_match(body, usize::from(at), left)?
                    } else if let Some(right) = self.spec_match_type(body, usize::from(at)) {
                        self.spec_container_type_match(&left, right)?
                    } else {
                        self.spec_type_junction_match(body, usize::from(at), &left)?
                            .0
                    };
                    stack.set_top(Value::truth(m != negate))?;
                    return Some(());
                }
                let memo = run.spec.kind_memos.get(usize::from(memo))?;
                let matched = match memo_answer(memo, kind) {
                    Some(m) => m,
                    None => {
                        let (m, by_kind) =
                            self.spec_scalar_type_match(body, usize::from(at), left)?;
                        if by_kind {
                            remember(memo, kind, m);
                        }
                        m
                    }
                };
                stack.set_top(Value::truth(matched != negate))?;
            }
            SOp::KeywordTerm(at) => stack.push(self.spec_keyword_term(body, usize::from(at))?)?,
            SOp::LitMatch(k, c) => {
                let topic = locals.get(usize::from(k))?;
                let literal = body.constants.get(usize::from(c))?;
                let m = super::vm_spec_body_ladder::literal_matches(topic, literal)?;
                stack.push(Value::truth(m))?;
            }
            SOp::MatchTruth { at, negate } => {
                let left = stack.peek(0)?.deref_container();
                let matched = self.spec_match_truth(body, usize::from(at), &left)?;
                stack.set_top(Value::truth(matched != negate))?;
            }
            SOp::MatchKeep { at, k, gives } => {
                let left = stack.peek(0)?.deref_container();
                let kept = locals.get_mut(usize::from(k))?;
                let v = self.spec_match_keep(body, (usize::from(at), gives), &left, kept)?;
                stack.set_top(v)?;
            }
            SOp::MatchCapture(..) | SOp::MatchNamed(..) => {
                let v = self.spec_match_read(body, op, &locals[..])?;
                stack.push(v)?;
            }
            SOp::MatchNums { at, negate } => {
                // `Num.ACCEPTS` / `Int.ACCEPTS` of a number: `NaN` accepts
                // `NaN`, anything else accepts what is `==` to it.
                let x = match KV::of(stack.peek(0)?)? {
                    KV::I(i) if i.unsigned_abs() < (1 << 53) => i as f64,
                    KV::F(f) => f,
                    _ => return None,
                };
                let (_, nums) = run.spec.match_nums.iter().find(|(a, _)| *a == at)?;
                let matched = nums
                    .iter()
                    .any(|n| if n.is_nan() { x.is_nan() } else { x == *n });
                stack.set_top(Value::truth(matched != negate))?;
            }
            SOp::AttrElems(idx) => {
                let n = match self.kernel_attr_elems(body, idx as usize, run.receiver) {
                    Some(n) => n,
                    None => {
                        // A cold attribute site: warm it by a read, once.
                        self.spec_attr_read(run, idx as usize)?;
                        self.kernel_attr_elems(body, idx as usize, run.receiver)?
                    }
                };
                stack.push(n.into_value())?;
            }
            SOp::NumMethod(m) => {
                let v = stack.peek(0)?.clone();
                let name = if m == 0 {
                    crate::sym!("abs")
                } else {
                    crate::sym!("isNaN")
                };
                let r = match (m, KV::of(&v)?) {
                    (0, KV::I(i)) => KV::I(i.checked_abs()?),
                    (0, KV::F(f)) => KV::F(f.abs()),
                    (1, KV::F(f)) => KV::B(f.is_nan()),
                    (1, KV::I(_)) => KV::B(false),
                    _ => return None,
                };
                if self.native_lever_a_user_override_sym(&v, name) {
                    return None;
                }
                stack.set_top(r.into_value())?;
            }
            SOp::LocalMeta(k, seed) => {
                let v = locals.get(usize::from(k))?;
                let v = match v.view() {
                    ValueView::Package(_) | ValueView::Nil => seed.value(),
                    _ => v.clone(),
                };
                stack.push(v)?;
            }
            _ => return None,
        }
        Some(())
    }

    /// `constraint` is a built-in type name nothing shadows, maybe with a
    /// smiley (`Bool:D`): what the frame's check resolves to itself.
    // Cost: O(|constraint|) plus the shadowing probes.
    pub(super) fn spec_plain_builtin_constraint(&self, constraint: &str) -> bool {
        let root = match constraint.split_once(':') {
            Some((root, "D" | "U" | "_")) => root,
            Some(_) => return false,
            None => constraint,
        };
        !root.is_empty()
            && !super::vm_spec_body_typed::value_decides_type(root)
            && !self.has_type_capture_binding(root)
            && !self.types.package_type_aliases.contains_name(root)
            && crate::runtime::utils::is_known_type_constraint(root)
            && !root
                .bytes()
                .any(|b| matches!(b, b':' | b'(' | b'[' | b'{' | b' '))
            && self.unshadowed_builtin_type_name(root)
    }

    /// Whether the built-in `UInt` takes `v`, a small `Int`; `false` too when
    /// the frame has to tell, or `UInt` may be another type here.
    // Cost: O(1) hash probes.
    pub(super) fn spec_uint_check(&self, v: &Value) -> bool {
        v.as_int().is_some_and(|n| n >= 0)
            && !self.has_type_capture_binding("UInt")
            && !self.types.package_type_aliases.contains_name("UInt")
            && self.unshadowed_builtin_type_name("UInt")
    }

    /// Whether `constraint` names a class the program declared at package
    /// scope (`Trie`, `Trie:D`), which no env binding, alias, type capture
    /// or subset of that name stands in for: its answer for an object is
    /// the class's, fixed until the registry is written.
    // Cost: O(1) hash probes and the env probe of the name.
    pub(super) fn spec_plain_class_constraint(&self, constraint: &str) -> bool {
        // A smiley is the text after the last single `:`; a package
        // qualifier (`A::B`) is the only other place a `:` may appear.
        let root = match constraint.rsplit_once(':') {
            Some((root, "D" | "U" | "_")) if !root.ends_with(':') => root,
            _ => constraint,
        };
        if root.is_empty()
            || root.starts_with(':')
            || root.ends_with(':')
            || root.replace("::", "").contains(':')
            || root.bytes().any(|b| matches!(b, b'(' | b'[' | b'{' | b' '))
            || self.has_type_capture_binding(root)
            || self.types.package_type_aliases.contains_name(root)
            || self.types.registry().subsets.contains_key(root)
            || !self.types.has_class(root)
        {
            return false;
        }
        let sym = Symbol::intern(root);
        self.env_leaves_type_name_as(sym, sym)
    }

    /// The type the match at body op `at` tests: the right side of a
    /// `SmartMatchExpr`, or the bare name of a `when T` clause that starts
    /// there (`vm_spec_body_given`).
    // Cost: the type lane's bare-word probe.
    fn spec_match_type(&self, body: &CompiledCode, at: usize) -> Option<Value> {
        let (from, to) = match body.ops.get(at)? {
            OpCode::SmartMatchExpr { rhs_end, .. } => (at + 1, *rhs_end as usize),
            OpCode::GetBareWord(..) => (at, at + 1),
            OpCode::LexImportCall { .. } => (at, at + 2),
            _ => return None,
        };
        self.spec_named_type(body, body.ops.get(from..to)?)
    }

    /// `left ~~ T` for the `SmartMatchExpr` at body op `at`, whose right
    /// side is a bare type name, as the frame's type lane answers it
    /// (`try_smart_match_type_lane`): only for a built-in scalar or an
    /// object of a program's class on the left and a type with no `ACCEPTS`
    /// of a user's, so no code runs.
    // Cost: the type lane's bare-word probe and one type test.
    fn spec_scalar_type_match(
        &mut self,
        body: &CompiledCode,
        at: usize,
        left: Value,
    ) -> Option<(bool, bool)> {
        match self.spec_match_type(body, at) {
            Some(right) => self.spec_plain_type_match(&left, right),
            None => self.spec_type_junction_match(body, at, &left),
        }
    }

    /// `left ~~ right` for a built-in scalar, a plain built-in container or
    /// an object of a program's class and a type object with no user
    /// `ACCEPTS`, and whether the kind of `left` fixes the answer.
    // Cost: O(1) expected: one type test, remembered.
    pub(super) fn spec_plain_type_match(
        &mut self,
        left: &Value,
        right: Value,
    ) -> Option<(bool, bool)> {
        let ty = right.package_symbol()?;
        if !left.is_builtin_scalar() && !self.spec_class_answers_match(left, ty) {
            return Some((self.spec_container_type_match(left, right)?, false));
        }
        if self.has_user_method_sym(ty.as_str(), crate::sym!("ACCEPTS")) {
            return None;
        }
        if let Some(m) = self.remembered_scalar_type_match(left, ty) {
            return Some((m, true));
        }
        let out = self
            .eval_smartmatch_with_junctions_ex(left.clone(), right, false, false)
            .ok()?;
        let m = match out.view() {
            ValueView::Bool(b) => b,
            _ => return None,
        };
        self.remember_scalar_type_match(left, ty, m);
        // A subset, `UInt` or a sized native type looks at the value: the
        // shared memo admits none of them, and neither does a class.
        let by_kind = !left.is_builtin_scalar()
            || self.remembered_scalar_type_match(left, ty).is_some()
            || self.spec_plain_class_constraint(ty.as_str());
        Some((m, by_kind))
    }

    /// Whether `left ~~ ty` asks nothing but the class of `left`: an object
    /// or type object of a class the program declared, no `Failure` (which
    /// a match handles), against another such class.
    // Cost: O(m) plus hash probes, m = the ancestors of `left`'s class.
    fn spec_class_answers_match(&self, left: &Value, ty: Symbol) -> bool {
        let class_name = match left.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(class_name) => class_name,
            _ => return false,
        };
        self.types.class_type_checks.is_empty()
            && self.types.has_class(class_name.as_str())
            && self.spec_plain_class_constraint(ty.as_str())
            && self
                .types
                .registry()
                .class_mro_readonly(class_name.as_str())
                .is_some_and(|mro| !mro.contains(&crate::sym!("Failure")))
    }

    /// The test of a junction of plain scalars against the bare type name on
    /// the right side of the `SmartMatchExpr` at body op `at`.
    // Cost: O(e), e = the junction's elements.
    fn spec_junction_type_match(
        &mut self,
        body: &CompiledCode,
        at: usize,
        left: Value,
    ) -> Option<bool> {
        let ValueView::Junction { kind, values } = left.view() else {
            return None;
        };
        if !values.iter().all(Value::is_builtin_scalar) {
            return None;
        }
        let right = self.spec_match_type(body, at)?;
        let ty = right.package_symbol()?;
        if self.has_user_method_sym(ty.as_str(), crate::sym!("ACCEPTS")) {
            return None;
        }
        if let Some(matched) = self.spec_eigenstates_type_match((kind, &values), &right) {
            return Some(matched);
        }
        self.eval_smartmatch_with_junctions_ex(left.clone(), right, false, false)
            .ok()?
            .as_bool()
    }
}
