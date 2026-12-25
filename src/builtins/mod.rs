pub(crate) mod arith;
pub(crate) mod backtrace_methods;
pub(crate) mod buf_bits;
pub(crate) mod buf_write_int;
pub(crate) mod buf_write_num;
pub(crate) mod builtin_type_methods;
pub(crate) mod cclass;
pub(crate) mod collation;
pub(crate) mod comb;
pub(crate) mod cross_product;
mod functions;
pub(crate) mod grapheme_index;
pub(crate) mod iterator_construct;
pub(crate) mod label;
pub(crate) mod lazy_scan;
pub(crate) mod lazy_slip;
pub(crate) mod map_hash_coerce;
pub(crate) mod math_prim;
pub(crate) mod method_introspection;
mod method_snapshot_index_gen;
pub(crate) mod method_table;
pub(crate) mod methods_0arg;
mod methods_narg;
pub(crate) mod mix_weight;
pub(crate) mod naive_word_wrapper;
pub(crate) mod native_base;
pub(crate) mod pack;
pub(crate) mod parameters;
pub(crate) mod parse_base;
pub(crate) mod primality;
pub(crate) mod quanthash_coerce;
pub(crate) mod rakudo_candidates;
pub(crate) mod rakudo_core_sub_names;
pub(crate) mod rakudo_protos;
pub(crate) mod range_bounds_int;
pub(crate) mod rng;
pub(crate) mod sampling;
pub(crate) mod seq_coerce;
pub(crate) use crate::value::sha1;
pub(crate) mod split;
pub(crate) mod str_prim;
pub(crate) mod stream_decoder;
pub(crate) mod string_pos;
pub(crate) mod substr;
pub(crate) mod transliterate;
pub(crate) mod unicode;
pub(crate) mod unicode_blocks;
// The general-category table and NFC live in `crate::ucd`, below the parser
// (issue #10779); these keep the old paths.
pub(crate) use crate::ucd::gc as unicode_gc;
pub(crate) use crate::ucd::normalize::nfc;
// Test-only: the generators and verifiers for the tables below. Declared with
// the `#[path]` form so `check-panic-surface` excludes them -- their
// `expect`/`panic!` calls are test scaffolding, where failing loudly is the
// correct behaviour, and should not consume the production panic budget.
pub(crate) use crate::ucd::unicode_name;
pub(crate) mod unicode_prop_class;
pub(crate) mod unicode_script;
mod unicode_script_data;
#[cfg(test)]
#[path = "unicode_script_gen.rs"]
mod unicode_script_gen;
pub(crate) mod uniprop;
mod uniprop_tables;
use crate::value::{RuntimeError, Value, ValueView};
use num_bigint::BigInt;
use num_traits::{One, Signed, Zero};

pub(crate) use crate::value::split_lines::split_lines_with_chomp;

/// `chomp` of a value: a plain Str that ends in no line break is returned
/// as-is (shared, not copied); anything else is stringified and chomped.
// Cost: O(1) when nothing is chomped from a plain Str; O(n) otherwise, n = chars.
pub(crate) fn chomp_value(v: &Value) -> Value {
    use crate::value::split_lines::without_final_line_break;
    if let Some(s) = v.as_str()
        && without_final_line_break(s).len() == s.len()
    {
        return v.clone();
    }
    Value::str_from(without_final_line_break(&v.to_string_value()))
}

pub(crate) use crate::value::flat::is_infinite_range;
pub(crate) use arith::{
    BitOp, arith_add, arith_div, arith_mod, arith_mod_op, arith_mul, arith_negate, arith_pow,
    arith_sub, bool_bitop, int_abs, int_abs_value, int_bitneg, int_bitop, int_cmp, int_div,
    int_gcd, int_lcm, int_operand, int_shift_left, int_shift_right, int_to_base, value_pred,
    value_succ,
};
pub(crate) use functions::build_junction;
pub(crate) use functions::epoch_nanos;
pub(crate) use functions::is_join_lazy;
pub(crate) use functions::join_flat;
pub(crate) use functions::native_function;
pub(crate) use functions::process_rusage;
pub(crate) use functions::{deitemize_flat_operand, flat_val, join_items_threading_junctions};
pub(crate) use method_table::{strip_undeclared_nameds, strip_undeclared_nameds_sym};
pub(crate) use methods_0arg::native_method_0arg;
pub(crate) use methods_narg::{
    associative_entries, buf_get_int_items, fmt_item_iterates, fmt_joinable_target, fmt_native,
    is_buf_like, is_fmt_nested_list, list_item_pair_split, native_base_with_options,
    native_method_1arg, native_method_1arg_without_table, pair_key_value, read_f32_endian,
    read_f64_endian, read_int_value, resolve_buf_index, validate_one_fmt_argument,
};
pub(crate) use unicode::{samecase_string, samemark_string};

/// Convert a floating-point number to a Rat using a continued fraction algorithm.
/// `epsilon` controls the precision: smaller epsilon means a closer approximation
/// (and typically larger numerator/denominator).
pub(crate) fn num_to_rat_with_epsilon(f: f64, epsilon: f64) -> Value {
    let negative = f < 0.0;
    let f_abs = f.abs();

    // From 2**53 on a float is an integer, and it may not fit the i64 below.
    if f_abs >= 9_007_199_254_740_992.0
        && let Some(int) = <num_bigint::BigInt as num_traits::FromPrimitive>::from_f64(f)
    {
        return crate::value::make_big_rat(int, num_bigint::BigInt::from(1));
    }

    // Continued fraction algorithm (Stern-Brocot / mediants)
    let mut p0: i64 = 0;
    let mut q0: i64 = 1;
    let mut p1: i64 = 1;
    let mut q1: i64 = 0;
    let mut x = f_abs;

    for _ in 0..64 {
        let a = x.floor() as i64;
        let p2 = a.saturating_mul(p1).saturating_add(p0);
        let q2 = a.saturating_mul(q1).saturating_add(q0);

        if q2 == 0 {
            break;
        }

        p0 = p1;
        q0 = q1;
        p1 = p2;
        q1 = q2;

        let approx = p1 as f64 / q1 as f64;
        if (approx - f_abs).abs() <= epsilon {
            break;
        }

        let frac = x - a as f64;
        if frac.abs() < 1e-30 {
            break;
        }
        x = 1.0 / frac;
    }

    let numer = if negative { -p1 } else { p1 };
    crate::value::make_rat(numer, q1)
}

/// Decode `bytes` with the named encoding, resolving the label through the same
/// alias table `.decode` uses (`latin-1`/`latin1`/`iso-8859-1` are one encoding).
/// `None` when the label is not a known encoding, so the caller can fall back.
///
/// The streaming `Encoding::Decoder` needs this: it used to decode every buffer
/// as UTF-8 regardless of the encoding it was built with, so
/// `Encoding::Registry.find('iso-8859-1').decoder()` — which is exactly how
/// Cro's HTTP header decoder is built — turned every high byte into U+FFFD.
pub(crate) fn decode_bytes_with_encoding_label(
    bytes: &[u8],
    label: &str,
) -> Option<Result<String, RuntimeError>> {
    let normalized = normalize_builtin_encoding_label(label)?;
    Some(decode_bytes_with_builtin_encoding(bytes, &normalized))
}

/// ADR-0118 §2.4's one decoder, applied to an IO handle's text read in its
/// default UTF-8 mode (`.get`, `.lines`, `.slurp`, `.readchars` to EOF, ...):
/// strict (invalid UTF-8 dies, as rakudo's decoder does, instead of turning
/// into U+FFFD) and NFC-normalized. The caller hands it a whole record or the
/// rest of the stream, so it always ends on a code point boundary (#9226).
// Cost: O(n), n = bytes.
pub(crate) fn decode_utf8_handle_text(bytes: &[u8]) -> Result<String, RuntimeError> {
    let bytes = bytes.strip_prefix("\u{FEFF}".as_bytes()).unwrap_or(bytes);
    stream_decoder::decode_stream(stream_decoder::Codec::Utf8, bytes)
}

/// [`decode_utf8_handle_text`] for a record the caller owns: valid UTF-8 (the
/// common case) becomes the `String` in place instead of being copied. Any
/// other input takes the borrowed decoder, so the two agree on every byte
/// sequence.
// Cost: O(n), n = bytes.
pub(crate) fn decode_utf8_handle_text_owned(bytes: Vec<u8>) -> Result<String, RuntimeError> {
    match String::from_utf8(bytes) {
        Ok(mut s) => {
            if s.starts_with('\u{FEFF}') {
                s.drain(..'\u{FEFF}'.len_utf8());
            }
            // The stream decoder escapes a literal U+10FFFD (ADR-17800).
            Ok(crate::grapheme_break::escape_literal_marker_owned(nfc(s)))
        }
        Err(err) => decode_utf8_handle_text(err.as_bytes()),
    }
}

/// One code point's bytes read off a UTF-8 handle (`read_utf8_char`): strict
/// like [`decode_utf8_handle_text`], but neither NFC-normalized nor BOM-stripped
/// -- a per-code-point reader seeks back by the decoded length, and
/// normalization belongs to the assembled grapheme, which its caller
/// normalizes.
// Cost: O(n), n = bytes (at most 4).
pub(crate) fn decode_utf8_code_point(bytes: &[u8]) -> Result<String, RuntimeError> {
    match std::str::from_utf8(bytes) {
        Ok(s) => Ok(s.to_string()),
        Err(_) => decode_bytes_unnormalized(bytes, "utf-8"),
    }
}

pub(crate) fn normalize_builtin_encoding_label(name: &str) -> Option<String> {
    let lowered = name.to_lowercase();
    let normalized = match lowered.as_str() {
        "utf8-c8" => "utf8-c8",
        "utf8" | "utf-8" => "utf-8",
        "utf16" | "utf-16" => "utf-16",
        "utf16le" | "utf-16le" => "utf-16le",
        "utf16be" | "utf-16be" => "utf-16be",
        "ascii" => "ascii",
        "latin-1" | "latin1" | "iso-8859-1" => "iso-8859-1",
        "windows932" | "windows-932" => "windows-932",
        "windows1251" | "windows-1251" => "windows-1251",
        "windows1252" | "windows-1252" => "windows-1252",
        other => {
            if encoding_rs::Encoding::for_label(other.as_bytes()).is_some() {
                other
            } else {
                return None;
            }
        }
    };
    Some(normalized.to_string())
}

/// The exact wording MoarVM raises for a byte-addressed buffer read past the
/// end (`nqp::readuint`/`readint`/`readnum`, and the `Buf`/`Blob`
/// `.read-uint*`/`.read-int*`/`.read-num*` methods that are implemented in
/// terms of the same underlying MoarVM op). MoarVM-op-based decoders
/// (`CBOR::Simple` among them) match this message by PREFIX in their own
/// `CATCH { when /^ 'MVMArray: read_buf out of bounds' / { ... } }` to turn
/// a truncated-input read into their own typed exception; mutsu's previous
/// wording for each of these call sites didn't share any common prefix with
/// this (or with each other), so that `when` never matched and the raw
/// low-level error always leaked out instead. `start` is always 0 here
/// (mutsu does not model a sliced/offset buffer VIEW distinct from its
/// backing storage, unlike MoarVM's `start`/`elems` pair), and `count` is
/// the requested read size in bytes — the CATCH regex only checks the
/// prefix, so the trailing numbers are cosmetic/diagnostic, not
/// contract-bearing, but kept in the same shape for a faithful message.
pub(crate) fn mvm_array_read_buf_oob_message(offset: i64, elems: usize, count: usize) -> String {
    format!("MVMArray: read_buf out of bounds offset {offset} start 0 elems {elems} count {count}")
}

/// The ` near bytes 63 64 ff` of a malformed UTF-8 error: the byte the decoder
/// stopped at and the ones before it, as MoarVM words it. `valid` is the
/// length of the well-formed prefix, `bad_len` that of the sequence after it.
// Cost: O(1).
fn malformed_utf8_near(bytes: &[u8], valid: usize, bad_len: usize) -> String {
    // After a lead byte the decoder stops at the byte that does not continue
    // the sequence; a byte that cannot start one stops it at once.
    let starts_sequence = matches!(bytes[valid], 0xc2..=0xf4);
    let stop = if starts_sequence {
        valid + bad_len
    } else {
        valid
    };
    // MoarVM leaves the first byte of the text out.
    let first = stop.saturating_sub(2).max(1);
    let near: Vec<String> = bytes
        .get(first..=stop)
        .unwrap_or_default()
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    match near.len() {
        0 => String::new(),
        1 => format!(" near byte {}", near[0]),
        _ => format!(" near bytes {}", near.join(" ")),
    }
}

fn utf8_line_col(prefix: &[u8]) -> (usize, usize) {
    let s = std::str::from_utf8(prefix).unwrap_or("");
    let (mut line, mut col) = (1usize, 1usize);
    for ch in s.chars() {
        if ch == '\n' {
            line += 1;
            col = 1;
        } else {
            col += 1;
        }
    }
    (line, col)
}

fn decode_utf16_bytes(bytes: &[u8], big_endian: bool) -> Result<String, RuntimeError> {
    if !bytes.len().is_multiple_of(2) {
        return Err(RuntimeError::new(
            "Malformed UTF-16 stream: odd byte length (terminated mid-code-unit)",
        ));
    }
    let units: Vec<u16> = bytes
        .as_chunks::<2>()
        .0
        .iter()
        .map(|&chunk| {
            if big_endian {
                u16::from_be_bytes(chunk)
            } else {
                u16::from_le_bytes(chunk)
            }
        })
        .collect();
    // Strict decode: an unpaired surrogate is malformed and throws (Rakudo
    // rejects invalid UTF-16 rather than substituting U+FFFD).
    char::decode_utf16(units.iter().copied())
        .map(|r| r.map_err(|_| ()))
        .collect::<Result<String, ()>>()
        .map_err(|()| RuntimeError::new("Malformed UTF-16 string: unpaired surrogate (line 1)"))
}

fn decode_bytes_with_builtin_encoding(
    bytes: &[u8],
    encoding_name: &str,
) -> Result<String, RuntimeError> {
    // utf8-c8 deliberately keeps invalid bytes as synthetic code points, so it
    // must not be normalized — that is the whole point of the encoding.
    if encoding_name == "utf8-c8" {
        return Ok(crate::runtime::utf8_c8::decode_utf8_c8(bytes));
    }
    // A literal U+10FFFD is escaped so it is not read as a utf8-c8 synthetic
    // (ADR-17800).
    decode_bytes_unnormalized(bytes, encoding_name).map(|s| {
        let s = nfc(s);
        match crate::runtime::utf8_c8::escape_literal_marker(&s) {
            std::borrow::Cow::Borrowed(_) => s,
            std::borrow::Cow::Owned(escaped) => escaped,
        }
    })
}

fn decode_bytes_unnormalized(bytes: &[u8], encoding_name: &str) -> Result<String, RuntimeError> {
    match encoding_name {
        "utf8-c8" => Ok(crate::runtime::utf8_c8::decode_utf8_c8(bytes)),
        "ascii" => {
            // Strict ASCII decode: Raku throws on any byte > 127 rather than
            // substituting a replacement character.
            if let Some(b) = bytes.iter().find(|b| **b > 0x7F) {
                return Err(RuntimeError::new(format!(
                    "Will not decode invalid ASCII (code point ({}) > 127 found)",
                    b
                )));
            }
            Ok(bytes.iter().map(|b| *b as char).collect())
        }
        "iso-8859-1" => Ok(bytes.iter().map(|b| *b as char).collect()),
        "utf-16" => {
            if bytes.len() >= 2 && bytes[0] == 0xFE && bytes[1] == 0xFF {
                decode_utf16_bytes(&bytes[2..], true)
            } else if bytes.len() >= 2 && bytes[0] == 0xFF && bytes[1] == 0xFE {
                decode_utf16_bytes(&bytes[2..], false)
            } else {
                decode_utf16_bytes(bytes, false)
            }
        }
        "utf-16le" => decode_utf16_bytes(bytes, false),
        "utf-16be" => decode_utf16_bytes(bytes, true),
        "utf-8" => match std::str::from_utf8(bytes) {
            Ok(s) => Ok(s.strip_prefix('\u{FEFF}').unwrap_or(s).to_string()),
            Err(e) => {
                let vup = e.valid_up_to();
                if e.error_len().is_none() {
                    Err(RuntimeError::new(
                        "Malformed termination of UTF-8 string".to_string(),
                    ))
                } else {
                    let (line, col) = utf8_line_col(&bytes[..vup]);
                    let near = malformed_utf8_near(bytes, vup, e.error_len().unwrap_or(1));
                    Err(RuntimeError::new(format!(
                        "Malformed UTF-8{near} at line {line} col {col}"
                    )))
                }
            }
        },
        _ => {
            let label = if encoding_name == "windows-932" {
                "shift_jis"
            } else {
                encoding_name
            };
            let enc = encoding_rs::Encoding::for_label(label.as_bytes()).ok_or_else(|| {
                RuntimeError::new(format!("Unknown encoding '{}'", encoding_name))
            })?;
            crate::runtime::Interpreter::decode_encoding_rs(enc, bytes, None)
        }
    }
}

fn decode_buf_target_bytes(target: &Value, encoding_name: &str) -> Option<Vec<u8>> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };

    if !crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) {
        return None;
    }

    let map = attributes.as_map();
    if !crate::value::value_buf::has_buf_elems_in(&map) {
        return None;
    }
    let cn = class_name.resolve();
    // buf16 / blob16 / Buf[uint16] / Blob[uint16] / utf16 all store 16-bit
    // code units; expand each to 2 bytes. `buf_elem_width` recognizes every
    // spelling (it just checks the class name for "16"/"32"/"64"), unlike an
    // explicit name list which previously missed the capitalized `Blob`
    // family (`blob16.new(...).decode('utf-16')` silently truncated each
    // 16-bit code unit to its low byte before this fix, corrupting any
    // surrogate pair — `CBOR::Simple`'s `01-basic.rakutest` test 53 hit
    // exactly this via `blob16.new(0xd800, 0xdd51).decode('utf-16')`).
    let is_wide = crate::value::value_buf::buf_elem_width(&cn) == 2;
    if is_wide {
        let items = crate::value::value_buf::buf_elems_in(&map).unwrap_or_default();
        let use_be = encoding_name == "utf-16be";
        let mut out = Vec::with_capacity(items.len() * 2);
        for item in items.iter() {
            let unit = match item.view() {
                ValueView::Int(i) => i as u16,
                _ => 0u16,
            };
            let pair = if use_be {
                unit.to_be_bytes()
            } else {
                unit.to_le_bytes()
            };
            out.extend_from_slice(&pair);
        }
        Some(out)
    } else {
        Some(crate::value::value_buf::buf_bytes_in(&map).unwrap_or_default())
    }
}

/// The encoding `.decode` assumes when none is named: only `utf16` decodes as
/// UTF-16; `buf16`/`blob16` apply `utf-8` to their (little-endian expanded)
/// bytes, as Rakudo does.
// Cost: O(1).
pub(crate) fn default_decode_encoding(class_name: &str) -> &'static str {
    if class_name == "utf16" {
        "utf-16"
    } else {
        "utf-8"
    }
}

/// `.Str` of an encoded-string buffer: rakudo's `utf8` and `utf16` decode
/// (`utf16.new(0x41).Str` is "A"). `None` for any other value, whose `.Str`
/// refuses with `X::Buf::AsStr` (or is not a buffer at all). Every place that
/// stringifies a buffer (`.Str`/`.Stringy`, `~`, interpolation, the string
/// comparators) asks this one rule.
// Cost: O(1) for a non-`utf8`/`utf16` value, O(e) to decode, e = elements.
pub(crate) fn decode_encoded_string(target: &Value) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { class_name, .. } = target.view() else {
        return None;
    };
    let encoding = match class_name.as_str() {
        "utf8" => "utf-8",
        "utf16" => "utf-16",
        _ => return None,
    };
    decode_buf_method(target, Some(encoding))
}

pub(crate) fn decode_buf_method(
    target: &Value,
    encoding: Option<&str>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { class_name, .. } = target.view() else {
        return None;
    };
    if !crate::runtime::utils::is_buf_or_blob_class(class_name.as_str()) {
        return None;
    }

    let cn = class_name.resolve();
    let encoding_name = encoding.unwrap_or(default_decode_encoding(&cn));
    let normalized = normalize_builtin_encoding_label(encoding_name)?;
    let bytes = decode_buf_target_bytes(target, &normalized)?;
    Some(decode_bytes_with_builtin_encoding(&bytes, &normalized).map(Value::str))
}

fn normalized_mod(value: BigInt, modulus: &BigInt) -> BigInt {
    let mut r = value % modulus;
    if r.is_negative() {
        r += modulus;
    }
    r
}

fn extended_gcd(a: BigInt, b: BigInt) -> (BigInt, BigInt, BigInt) {
    let mut old_r = a;
    let mut r = b;
    let mut old_s = BigInt::one();
    let mut s = BigInt::zero();
    let mut old_t = BigInt::zero();
    let mut t = BigInt::one();

    while !r.is_zero() {
        let q = &old_r / &r;
        let next_r = old_r - &q * &r;
        old_r = r;
        r = next_r;

        let next_s = old_s - &q * &s;
        old_s = s;
        s = next_s;

        let next_t = old_t - q * &t;
        old_t = t;
        t = next_t;
    }

    if old_r.is_negative() {
        (-old_r, -old_s, -old_t)
    } else {
        (old_r, old_s, old_t)
    }
}

fn modular_inverse(a: &BigInt, modulus: &BigInt) -> Option<BigInt> {
    let a = normalized_mod(a.clone(), modulus);
    let (g, x, _) = extended_gcd(a, modulus.clone());
    if g != BigInt::one() {
        return None;
    }
    Some(normalized_mod(x, modulus))
}

pub(crate) fn expmod(
    base: &Value,
    exponent: &Value,
    modulus: &Value,
) -> Result<Value, RuntimeError> {
    if [base, exponent, modulus]
        .iter()
        .any(|operand| operand.is_package_value() || operand.is_nil())
    {
        return Err(RuntimeError::new(
            "Can only perform big integer operations on concrete objects",
        ));
    }
    let base = base.to_bigint();
    let exponent = exponent.to_bigint();
    let modulus = modulus.to_bigint();

    if modulus.is_zero() {
        return Err(RuntimeError::new("expmod: modulus must be non-zero"));
    }

    let modulus_abs = modulus.abs();
    if modulus_abs.is_one() {
        return Ok(Value::int(0));
    }

    let result = if exponent.is_negative() {
        let inv = modular_inverse(&base, &modulus_abs)
            .ok_or_else(|| RuntimeError::new("expmod: no modular inverse exists"))?;
        let pos_exponent = -exponent;
        inv.modpow(&pos_exponent, &modulus_abs)
    } else {
        let base_mod = normalized_mod(base, &modulus_abs);
        base_mod.modpow(&exponent, &modulus_abs)
    };

    Ok(Value::from_bigint(result))
}
