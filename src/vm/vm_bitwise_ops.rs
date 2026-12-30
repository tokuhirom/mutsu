//! Bitwise (and/or/xor) and shift ops for int, bool, and string operands.
use super::*;

/// A shift of the built-in operators, which can refuse its count.
type IntShift = fn(&Value, &Value) -> Result<Value, RuntimeError>;

impl Interpreter {
    /// Pop the two operands of an integer bitwise / shift operator. A
    /// `Failure` operand (e.g. `"A".Int` inside `$n +& ...`) throws its
    /// contained exception rather than being silently coerced to 0, and an
    /// object operand numifies through its user `.Numeric` first -- the way
    /// the prefix `+^` already did -- so `C.new +> 2` shifts what
    /// `C.new.Numeric` returns instead of the object's 0 (#9566).
    fn pop_int_bitop_operands(
        &mut self,
        name: &str,
    ) -> Result<Option<(Value, Value)>, RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        if let Some(value) = self.try_user_infix(name, &left, &right)? {
            self.stack.push(value);
            return Ok(None);
        }
        let left = self.seq_operand_count(left.into_deref())?;
        let right = self.seq_operand_count(right.into_deref())?;
        let op = name
            .strip_prefix("infix:<")
            .and_then(|n| n.strip_suffix('>'));
        let (left, right) = self.defined_integer_operands(op.unwrap_or(name), left, right)?;
        crate::vm::vm_var_ops::throw_if_failure(&left)?;
        crate::vm::vm_var_ops::throw_if_failure(&right)?;
        let left = if crate::vm::vm_dispatch_helpers::value_needs_numeric_bridge(&left) {
            self.coerce_numeric_bridge_value(left)?
        } else {
            left
        };
        let right = if crate::vm::vm_dispatch_helpers::value_needs_numeric_bridge(&right) {
            self.coerce_numeric_bridge_value(right)?
        } else {
            right
        };
        Ok(Some((left, right)))
    }

    /// `+&` / `+|` / `+^` on two plain small `Int`s with no user `infix` of
    /// that name in scope: none of `pop_int_bitop_operands`' steps (user
    /// dispatch, Failure, numeric bridge) applies, so the operands are read
    /// where they sit and the shared primitive answers. `false` = not that
    /// shape, stack untouched.
    // Cost: O(1).
    #[inline(always)]
    fn try_small_int_bitop(&mut self, name: &str, op: crate::builtins::BitOp) -> bool {
        let n = self.stack.len();
        if n < 2 || self.stack[n - 1].as_int().is_none() || self.stack[n - 2].as_int().is_none() {
            return false;
        }
        if self.user_infix_override(name) {
            return false;
        }
        let result = crate::builtins::int_bitop(&self.stack[n - 2], &self.stack[n - 1], op);
        self.stack.truncate(n - 2);
        self.stack.push(result);
        true
    }

    /// `+<` / `+>` on two plain small `Int`s, as [`Self::try_small_int_bitop`].
    /// A refused shift declines, and the general path reports it.
    // Cost: O(s) for a result that needs a big integer, s = shift; else O(1).
    #[inline(always)]
    fn try_small_int_shift(&mut self, name: &str, op: IntShift) -> bool {
        let [.., left, right] = self.stack.as_slice() else {
            return false;
        };
        if left.as_int().is_none() || right.as_int().is_none() || self.user_infix_override(name) {
            return false;
        }
        let Ok(result) = op(left, right) else {
            return false;
        };
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(result);
        true
    }

    // Cost: O(b + c), b = operand bits, c = operator dispatch and any user call.
    pub(super) fn exec_bit_and_op(&mut self) -> Result<(), RuntimeError> {
        if self.try_small_int_bitop("infix:<+&>", crate::builtins::BitOp::And) {
            return Ok(());
        }
        if self.thread_infix("infix:<+&>", Self::exec_bit_and_op)? {
            return Ok(());
        }
        let Some((left, right)) = self.pop_int_bitop_operands("infix:<+&>")? else {
            return Ok(());
        };
        let result = crate::builtins::int_bitop(&left, &right, crate::builtins::BitOp::And);
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(b + c), b = operand bits, c = operator dispatch and any user call.
    pub(super) fn exec_bit_or_op(&mut self) -> Result<(), RuntimeError> {
        if self.try_small_int_bitop("infix:<+|>", crate::builtins::BitOp::Or) {
            return Ok(());
        }
        if self.thread_infix("infix:<+|>", Self::exec_bit_or_op)? {
            return Ok(());
        }
        let Some((left, right)) = self.pop_int_bitop_operands("infix:<+|>")? else {
            return Ok(());
        };
        let result = crate::builtins::int_bitop(&left, &right, crate::builtins::BitOp::Or);
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(b + c), b = operand bits, c = operator dispatch and any user call.
    pub(super) fn exec_bit_xor_op(&mut self) -> Result<(), RuntimeError> {
        if self.try_small_int_bitop("infix:<+^>", crate::builtins::BitOp::Xor) {
            return Ok(());
        }
        if self.thread_infix("infix:<+^>", Self::exec_bit_xor_op)? {
            return Ok(());
        }
        let Some((left, right)) = self.pop_int_bitop_operands("infix:<+^>")? else {
            return Ok(());
        };
        let result = crate::builtins::int_bitop(&left, &right, crate::builtins::BitOp::Xor);
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(b + s + c), b = operand bits, s = shift, c = dispatch and any user call.
    pub(super) fn exec_bit_shift_left_op(&mut self) -> Result<(), RuntimeError> {
        if self.try_small_int_shift("infix:<+<>", crate::builtins::int_shift_left) {
            return Ok(());
        }
        if self.thread_infix("infix:<+<>", Self::exec_bit_shift_left_op)? {
            return Ok(());
        }
        let Some((left, right)) = self.pop_int_bitop_operands("infix:<+<>")? else {
            return Ok(());
        };
        let result = crate::builtins::int_shift_left(&left, &right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(b + c), b = operand bits, c = operator dispatch and any user call.
    pub(super) fn exec_bit_shift_right_op(&mut self) -> Result<(), RuntimeError> {
        if self.try_small_int_shift("infix:<+>>", crate::builtins::int_shift_right) {
            return Ok(());
        }
        if self.thread_infix("infix:<+>>", Self::exec_bit_shift_right_op)? {
            return Ok(());
        }
        let Some((left, right)) = self.pop_int_bitop_operands("infix:<+>>")? else {
            return Ok(());
        };
        let result = crate::builtins::int_shift_right(&left, &right)?;
        self.stack.push(result);
        Ok(())
    }

    /// `?|`, `?&` and `?^`: the operator over the operands' `Bool`, a user
    /// `Bool` method and a Regex's match against `$_` included.
    // Cost: as `eval_truthy_result` of the two operands.
    pub(super) fn exec_bool_bitop(
        &mut self,
        op: crate::builtins::BitOp,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let left = Value::truth(self.eval_truthy_result(&left)?);
        let right = Value::truth(self.eval_truthy_result(&right)?);
        self.stack
            .push(crate::builtins::bool_bitop(&left, &right, op));
        Ok(())
    }

    /// `~&`, `~|` or `~^` of two values: Blobs element by element, any other
    /// pair by the texts they stringify to (an object's own `Str`; a type
    /// object warns and is empty). The opcodes, the called forms and the
    /// metaoperators' element step share it.
    // Cost: O(n1 + n2), n = chars (or elements of a Blob), plus the operands'
    // `Str`.
    pub(super) fn str_bitwise_values(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        super::vm_undefined_operands::refuse_mu_operand(op, &left, &right)?;
        let (left, right) = if Self::is_buf_value(&left) || Self::is_buf_value(&right) {
            // A type object beside the buffer is the empty string.
            (
                self.stringy_unless_defined(left)?,
                self.stringy_unless_defined(right)?,
            )
        } else {
            let left = self.coerce_stringy_operand(left)?;
            (left, self.coerce_stringy_operand(right)?)
        };
        match op {
            "~&" => Self::str_bitwise_op(&left, &right, |a, b| a & b, false),
            "~|" => Self::str_bitwise_op(&left, &right, |a, b| a | b, true),
            _ => Self::str_bitwise_op(&left, &right, |a, b| a ^ b, true),
        }
    }

    /// `value`, or what a type object is as a string (with its warning).
    // Cost: O(1) for a defined value.
    fn stringy_unless_defined(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if value.is_package_value() {
            return self.coerce_stringy_operand(value);
        }
        Ok(value)
    }

    /// String bitwise AND (~&): AND corresponding codepoints of two strings.
    /// Delegates to the shared `str_bitwise_op` so the opcode path (used by
    /// `$x ~&= …`) matches the `infix:<~&>` builtin exactly: codepoint-wise
    /// (not byte-wise), truncating to the **shorter** operand (`~&` does not
    /// pad), with NFC normalization. Also handles `Buf` operands.
    pub(super) fn exec_str_bit_and_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<~&>", Self::exec_str_bit_and_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.str_bitwise_values("~&", left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// String bitwise OR (~|): OR corresponding codepoints; pads to the longer
    /// operand. Delegates to the shared `str_bitwise_op` (see `~&` above).
    pub(super) fn exec_str_bit_or_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<~|>", Self::exec_str_bit_or_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.str_bitwise_values("~|", left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// String bitwise XOR (~^): XOR corresponding codepoints; pads to the longer
    /// operand. Delegates to the shared `str_bitwise_op` (see `~&` above).
    pub(super) fn exec_str_bit_xor_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<~^>", Self::exec_str_bit_xor_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let result = self.str_bitwise_values("~^", left, right)?;
        self.stack.push(result);
        Ok(())
    }

    /// String bitwise shift left (~<): treat the left string's bytes as a
    /// big-endian bit string and shift it left by N bits (`"a" ~< 8` → `"a\0"`,
    /// i.e. the value times 2**N, appending low-order zero bits).
    pub(super) fn exec_str_shift_left_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let n = shift_count(&right);
        let l = left.to_string_value();
        let out = str_shift_left_bytes(l.as_bytes(), n);
        self.stack
            .push(Value::str(String::from_utf8_lossy(&out).into_owned()));
    }

    /// String bitwise shift right (~>): treat the left string's bytes as a
    /// big-endian bit string and shift it right by N bits (`"aa" ~> 8` → `"a"`,
    /// dropping the low-order N bits).
    pub(super) fn exec_str_shift_right_op(&mut self) {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let n = shift_count(&right);
        let l = left.to_string_value();
        let out = str_shift_right_bytes(l.as_bytes(), n);
        self.stack
            .push(Value::str(String::from_utf8_lossy(&out).into_owned()));
    }
}

/// Coerce a shift-count operand to a non-negative bit count.
fn shift_count(v: &Value) -> usize {
    match v.view() {
        ValueView::Int(i) => i.max(0) as usize,
        ValueView::Num(f) => (f as i64).max(0) as usize,
        _ => v.to_string_value().parse::<i64>().unwrap_or(0).max(0) as usize,
    }
}

/// Read bit `k` (counted from the least-significant bit) of a big-endian byte
/// string, where `bytes[bytes.len()-1]` is the least-significant byte.
fn get_bit_be(bytes: &[u8], k: usize) -> bool {
    let byte_from_end = k / 8;
    if byte_from_end >= bytes.len() {
        return false;
    }
    let idx = bytes.len() - 1 - byte_from_end;
    (bytes[idx] >> (k % 8)) & 1 == 1
}

fn set_bit_be(bytes: &mut [u8], k: usize) {
    let byte_from_end = k / 8;
    let idx = bytes.len() - 1 - byte_from_end;
    bytes[idx] |= 1 << (k % 8);
}

fn str_shift_left_bytes(input: &[u8], n: usize) -> Vec<u8> {
    let in_bits = input.len() * 8;
    if in_bits == 0 {
        return Vec::new();
    }
    let out_len = (in_bits + n).div_ceil(8).max(1);
    let mut out = vec![0u8; out_len];
    for k in 0..in_bits {
        if get_bit_be(input, k) {
            set_bit_be(&mut out, k + n);
        }
    }
    out
}

fn str_shift_right_bytes(input: &[u8], n: usize) -> Vec<u8> {
    let in_bits = input.len() * 8;
    if n >= in_bits {
        return Vec::new();
    }
    let out_len = (in_bits - n).div_ceil(8).max(1);
    let mut out = vec![0u8; out_len];
    for k in n..in_bits {
        if get_bit_be(input, k) {
            set_bit_be(&mut out, k - n);
        }
    }
    out
}
