//! Running a fused index scan ([`TrOp::IndexScanRun`](crate::trir_ir::TrOp::IndexScanRun)); the fusion itself is
//! `trir_compile::index_scan` (#8673).

use crate::runtime::Interpreter;
use crate::value::RuntimeError;

/// [`Interpreter::trir_index_scan_run`] over a `Uni`'s codepoints: the same
/// steps, in the same order, with the same stores into native slots `idx`
/// and `code`. `Some(true)` when a codepoint the mask does not cover stopped
/// it (at the first test), `Some(false)` when the index ran past the end, and
/// `None` -- having stored nothing -- when the first index is negative.
// Cost: O(k), k = codepoints scanned.
#[inline]
fn uni_index_scan(
    codes: &[u32],
    nl: &mut [i64],
    (idx, code): (usize, usize),
    mask: u128,
) -> Option<bool> {
    let start = crate::runtime::nqp_native::add_i(nl[idx], 1);
    let mut i = usize::try_from(start).ok()?;
    loop {
        // `i` only grows from a non-negative start and stops at `len`, so it
        // stays representable as the `i64` the slot holds.
        nl[idx] = i as i64;
        let Some(&cp) = codes.get(i) else {
            return Some(false);
        };
        nl[code] = i64::from(cp);
        if !(cp < 128 && mask >> cp & 1 == 1) {
            return Some(true);
        }
        i += 1;
    }
}

impl Interpreter {
    /// Run [`TrOp::IndexScanRun`](crate::trir_ir::TrOp::IndexScanRun) at `ip`: advance native slot `idx`, stop at
    /// `exit` once it is not below the elements of boxed slot `list`, read
    /// the codepoint there into native slot `code`, and go round while the
    /// mask says the tests would lead it back. Answers the op to continue
    /// at: `exit`, or `ip + 6` (the first test) for a codepoint the mask does
    /// not cover. Exactly what the six ops it heads do, in the same order,
    /// with the same element count and read (`trir_local_elems`,
    /// `trir_atpos_i`).
    // Cost: O(k), k = codepoints scanned.
    pub(super) fn trir_index_scan_run(
        &mut self,
        ip: usize,
        (idx, list, code): (usize, usize, usize),
        mask: u128,
        exit: usize,
    ) -> Result<usize, RuntimeError> {
        // A `Uni` (what `str-escape`'s `.NFD` is) is scanned over its
        // codepoint slice, read once: nothing the scan runs can change the
        // list, so its length and elements are the ones every step of the
        // loop below would read. A negative start index takes the general
        // loop, whose `atpos_i` answers it.
        let trir = &mut self.trir;
        if let Some(next) = crate::runtime::nqp_backing::with_uni_codes(&trir.ol[list], |codes| {
            uni_index_scan(codes.as_slice(), &mut trir.nl, (idx, code), mask)
        }) && let Some(left_at_test) = next
        {
            return Ok(if left_at_test { ip + 6 } else { exit });
        }
        loop {
            let i = crate::runtime::nqp_native::add_i(self.trir.nl[idx], 1);
            self.trir.nl[idx] = i;
            if i >= self.trir_local_elems(list)? {
                return Ok(exit);
            }
            let cp = crate::trir::exec_str::trir_atpos_i(&self.trir.ol[list], i)?;
            self.trir.nl[code] = cp;
            if !((0..128).contains(&cp) && mask >> cp & 1 == 1) {
                return Ok(ip + 6);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::uni_index_scan;

    /// The ASCII letters and space: what a plain string's tests send back.
    fn letters() -> u128 {
        (u128::from(b'a')..=u128::from(b'z'))
            .chain([u128::from(b' ')])
            .fold(0, |m, c| m | 1 << c)
    }

    #[test]
    fn runs_to_the_end_leaving_the_index_at_the_length() {
        let codes: Vec<u32> = b"ab c".iter().map(|&b| u32::from(b)).collect();
        let mut nl = vec![-1, 0];
        assert_eq!(
            uni_index_scan(&codes, &mut nl, (0, 1), letters()),
            Some(false)
        );
        assert_eq!(nl, vec![4, i64::from(b'c')]);
    }

    #[test]
    fn stops_at_an_uncovered_codepoint_with_it_read() {
        let codes: Vec<u32> = b"a\"b".iter().map(|&b| u32::from(b)).collect();
        let mut nl = vec![-1, 0];
        assert_eq!(
            uni_index_scan(&codes, &mut nl, (0, 1), letters()),
            Some(true)
        );
        assert_eq!(nl, vec![1, i64::from(b'"')]);
        // Resumed after the escape, it goes on from the next index.
        assert_eq!(
            uni_index_scan(&codes, &mut nl, (0, 1), letters()),
            Some(false)
        );
        assert_eq!(nl, vec![3, i64::from(b'b')]);
    }

    #[test]
    fn a_codepoint_past_the_mask_width_is_uncovered() {
        let codes = vec![0x1F600];
        let mut nl = vec![-1, 0];
        assert_eq!(
            uni_index_scan(&codes, &mut nl, (0, 1), u128::MAX),
            Some(true)
        );
        assert_eq!(nl, vec![0, 0x1F600]);
    }

    #[test]
    fn an_empty_list_exits_at_once() {
        let mut nl = vec![-1, 7];
        assert_eq!(uni_index_scan(&[], &mut nl, (0, 1), letters()), Some(false));
        assert_eq!(nl, vec![0, 7]);
    }

    #[test]
    fn a_negative_first_index_is_left_to_the_general_loop() {
        let mut nl = vec![-5, 7];
        assert_eq!(uni_index_scan(&[97], &mut nl, (0, 1), letters()), None);
        assert_eq!(nl, vec![-5, 7]);
    }
}
