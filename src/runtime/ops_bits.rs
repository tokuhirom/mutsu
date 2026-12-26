use super::*;

impl Interpreter {
    /// Throws an unhandled `Failure` operand of an operator that has no opcode
    /// of its own and reads its operands' values. The generic infix paths ask
    /// before [`Self::apply_reduction_op`], whose errors they take for "no such
    /// operator".
    // Cost: O(1).
    pub(crate) fn refuse_failure_operands(
        op: &str,
        left: &Value,
        right: &Value,
    ) -> Result<(), RuntimeError> {
        if matches!(op, "~&" | "~|" | "~^" | "minmax" | "(==)" | "≡" | "≢") {
            Self::unhandled_failure_error(left)?;
            Self::unhandled_failure_error(right)?;
        }
        Ok(())
    }

    pub(crate) fn str_bitwise_op(
        left: &Value,
        right: &Value,
        op: fn(u32, u32) -> u32,
        pad_to_max: bool,
    ) -> Result<Value, RuntimeError> {
        Self::unhandled_failure_error(left)?;
        Self::unhandled_failure_error(right)?;
        if Self::is_buf_value(left) && Self::is_buf_value(right) {
            return Ok(Self::buf_bitwise_op(left, right, op));
        }
        // Beside anything but another Blob, a Blob is asked for its text.
        if let Some(buf) = [left, right].into_iter().find(|v| Self::is_buf_value(v)) {
            return Err(Self::buf_as_str_error(buf, "Stringy"));
        }
            // For strings, operate on Unicode codepoints (ordinal values)
            let ls = crate::runtime::utils::coerce_to_str(left);
            let rs = crate::runtime::utils::coerce_to_str(right);
            let lc: Vec<u32> = ls.chars().map(|c| c as u32).collect();
            let rc: Vec<u32> = rs.chars().map(|c| c as u32).collect();
            let len = if pad_to_max {
                lc.len().max(rc.len())
            } else {
                lc.len().min(rc.len())
            };
            let mut out = String::with_capacity(len);
            for i in 0..len {
                let a = lc.get(i).copied().unwrap_or(0);
                let b = rc.get(i).copied().unwrap_or(0);
                let result_cp = op(a, b);
                if let Some(ch) = char::from_u32(result_cp) {
                    out.push(ch);
                }
            }
            // Apply NFC normalization to the result
            use unicode_normalization::UnicodeNormalization;
            Ok(Value::str(out.nfc().collect::<String>()))
    }

    /// A string-bitwise operator over two Blobs: `op` of their elements, the
    /// shorter one extended with zeros, in a Blob of the left operand's type.
    // Cost: O(n1 + n2), n = elements of each operand.
    fn buf_bitwise_op(left: &Value, right: &Value, op: fn(u32, u32) -> u32) -> Value {
        use crate::value::value_buf;
        let elements = |v: &Value| -> Vec<i64> {
            let ValueView::Instance { attributes, .. } = v.view() else {
                return Vec::new();
            };
            value_buf::buf_elems_or_empty(&attributes)
                .iter()
                .map(crate::runtime::utils::to_int)
                .collect()
        };
        let (l, r) = (elements(left), elements(right));
        // `op` works bit by bit, so on the two halves of an element apart.
        let wide = |a: i64, b: i64| {
            let half = |shift: u32| {
                u64::from(op((a as u64 >> shift) as u32, (b as u64 >> shift) as u32)) << shift
            };
            Value::int((half(0) | half(32)) as i64)
        };
        let items = (0..l.len().max(r.len()))
            .map(|i| {
                wide(
                    l.get(i).copied().unwrap_or(0),
                    r.get(i).copied().unwrap_or(0),
                )
            })
            .collect();
        let class_name = Self::buf_class_name(left).unwrap_or_else(|| "Buf".to_string());
        value_buf::make_buf(crate::symbol::Symbol::intern(&class_name), items)
    }
}
