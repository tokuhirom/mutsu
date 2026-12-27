//! The enums the core declares (`Order`, `Endian`, `ProtocolFamily`,
//! `Signal`, `SeekType`, `FileChangeEvent`, `PromiseStatus`), as the one
//! table every layer that names them reads, and their names as constants of
//! the env's base tiers, built on first lookup (#19197, the rule of
//! ADR-19206).
//!
//! Every scope sees each enum's type name (`Order`), each variant bare
//! (`Less`) and each variant qualified (`Order::Less`). `Interpreter::new`
//! used to intern all ~120 of those names and build a value for each, ~10% of
//! a `say "hello"`'s instructions, for constants most programs never name.
//!
//! Now nothing is built at start-up. A name is recognized when it is interned:
//! [`is_name`] sets two bits of its symbol flags, one saying an env lookup may
//! find it, and one saying it is a built-in enum constant. A base tier that
//! misses such a symbol asks `get`, which builds the value on its first
//! lookup into a slot the whole process shares. The values are plain enum
//! data, so the slots hold nothing the collector has to trace.

use std::sync::OnceLock;

use crate::symbol::{Symbol, SymbolMemo};

/// A core enum: its name and its variants in declaration order. Its type
/// name reads as the enum's type object (`::('Order') === Order`, #21197).
pub struct BuiltinEnum {
    pub name: &'static str,
    pub variants: &'static [(&'static str, i64)],
}

impl BuiltinEnum {
    /// The index of the variant called `name`.
    // Cost: O(v), v = the enum's variants.
    pub fn variant_index(&self, name: &str) -> Option<usize> {
        self.variants
            .iter()
            .position(|(variant, _)| *variant == name)
    }
}

pub const ORDER: BuiltinEnum = BuiltinEnum {
    name: "Order",
    variants: &[("Less", -1), ("Same", 0), ("More", 1)],
};

pub const ENDIAN: BuiltinEnum = BuiltinEnum {
    name: "Endian",
    variants: &[("NativeEndian", 0), ("LittleEndian", 1), ("BigEndian", 2)],
};

pub const PROTOCOL_FAMILY: BuiltinEnum = BuiltinEnum {
    name: "ProtocolFamily",
    variants: &[
        ("PF_UNSPEC", 0),
        ("PF_INET", 1),
        ("PF_INET6", 2),
        ("PF_LOCAL", 3),
        ("PF_UNIX", 3),
        ("PF_MAX", 4),
    ],
};

pub const PROTOCOL_TYPE: BuiltinEnum = BuiltinEnum {
    name: "ProtocolType",
    variants: &[("PROTO_TCP", 6), ("PROTO_UDP", 17)],
};

pub const SOCKET_TYPE: BuiltinEnum = BuiltinEnum {
    name: "SocketType",
    variants: &[
        ("SOCK_PACKET", 0),
        ("SOCK_STREAM", 1),
        ("SOCK_DGRAM", 2),
        ("SOCK_RAW", 3),
        ("SOCK_RDM", 4),
        ("SOCK_SEQPACKET", 5),
        ("SOCK_MAX", 6),
    ],
};

/// Every signal MoarVM lists, including the ones this platform lacks (value
/// 0), so `Signal.keys` is complete as in Rakudo.
pub const SIGNAL: BuiltinEnum = BuiltinEnum {
    name: "Signal",
    variants: &crate::signal_table::SIGNALS,
};

/// The `SeekType` enum used by `IO::Handle.seek` (and user IO classes that
/// subclass it, e.g. `IO::Blob`). A real enum makes `SeekType:D` parameter
/// and default type checks pass and the values smartmatch `SeekType`.
pub const SEEK_TYPE: BuiltinEnum = BuiltinEnum {
    name: "SeekType",
    variants: &[
        ("SeekFromBeginning", 0),
        ("SeekFromCurrent", 1),
        ("SeekFromEnd", 2),
    ],
};

pub const FILE_CHANGE_EVENT: BuiltinEnum = BuiltinEnum {
    name: "FileChangeEvent",
    variants: &[("FileChanged", 1), ("FileRenamed", 2)],
};

/// `Promise.status` answers one of these, so `$p.status == Kept` compares
/// enum values numerically and `when Kept` smartmatches the enum.
pub const PROMISE_STATUS: BuiltinEnum = BuiltinEnum {
    name: "PromiseStatus",
    variants: &[("Planned", 0), ("Kept", 1), ("Broken", 2)],
};

/// The core enums. No two of them share a variant name (a unit test pins
/// it), so a bare variant names exactly one constant.
pub const ENUMS: [&BuiltinEnum; 9] = [
    &ORDER,
    &ENDIAN,
    &PROTOCOL_FAMILY,
    &PROTOCOL_TYPE,
    &SOCKET_TYPE,
    &SIGNAL,
    &SEEK_TYPE,
    &FILE_CHANGE_EVENT,
    &PROMISE_STATUS,
];

/// The most variants an enum has (`Signal`'s 35), plus the type name's slot.
pub const SLOTS_PER_ENUM: usize = 36;

/// A constant: enum `enum_index`, and slot 0 for its type name or `v + 1` for
/// its variant `v`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Constant {
    pub enum_index: usize,
    pub slot: usize,
}

impl Constant {
    // Cost: O(1).
    pub fn encode(self) -> u16 {
        // + 1: 0 is "not a constant" in the memo.
        (self.enum_index * SLOTS_PER_ENUM + self.slot + 1) as u16
    }

    // Cost: O(1).
    pub fn decode(code: u16) -> Option<Self> {
        let n = (code as usize).checked_sub(1)?;
        Some(Self {
            enum_index: n / SLOTS_PER_ENUM,
            slot: n % SLOTS_PER_ENUM,
        })
    }
}

/// The enum whose type name is `name`.
// Cost: O(|name|).
fn enum_named(name: &str) -> Option<usize> {
    ENUMS.iter().position(|e| e.name == name)
}

/// The constant spelled `name`, if any.
// Cost: O(e + v) string compares, e = enums, v = variants of one enum; a name
// that does not start with an ASCII capital is rejected at once.
pub fn constant(name: &str) -> Option<Constant> {
    if !name.as_bytes().first().is_some_and(u8::is_ascii_uppercase) {
        return None;
    }
    // A type name, or one of the known `Enum::Variant` texts: match the
    // enum's name as a prefix, then nothing or the separator and a variant (this
    // runs once per symbol, when its flags are computed, so it cannot reach
    // for `qualified`, which interns).
    for (enum_index, e) in ENUMS.iter().enumerate() {
        let Some(rest) = name.strip_prefix(e.name) else {
            continue;
        };
        if rest.is_empty() {
            return Some(Constant {
                enum_index,
                slot: 0,
            });
        }
        if let Some(variant) = rest.strip_prefix(':').and_then(|r| r.strip_prefix(':'))
            && let Some(v) = e.variant_index(variant)
        {
            return Some(Constant {
                enum_index,
                slot: v + 1,
            });
        }
    }
    variant_named(name).map(|(enum_index, v)| Constant {
        enum_index,
        slot: v + 1,
    })
}

/// The enum and variant index of the bare variant `name`.
// Cost: O(V) string compares, V = the variants outside `Signal` (about 20); a
// `SIG` name searches `Signal` only.
pub fn variant_named(name: &str) -> Option<(usize, usize)> {
    if name.starts_with("SIG") {
        let signal = enum_named(SIGNAL.name)?;
        return SIGNAL.variant_index(name).map(|v| (signal, v));
    }
    ENUMS
        .iter()
        .enumerate()
        .filter(|(_, en)| en.name != SIGNAL.name)
        .find_map(|(e, en)| en.variant_index(name).map(|v| (e, v)))
}

/// Whether `name` is a constant of the base tiers. Called once per symbol, by
/// the symbol flags' computation.
// Cost: as `constant`.
pub fn is_name(name: &str) -> bool {
    constant(name).is_some()
}

/// Whether `name` is a variant of a core enum (`Same`, `Kept`,
/// `LittleEndian`, `SIGINT`), which every scope reads as a bare term: a
/// complete nullary expression, never the head of a listop call (the
/// then-branch of `1 ?? More !! Less`, the matcher of `when
/// SeekFromBeginning { ... }`, #7954).
// Cost: as `variant_named`.
pub fn is_variant(name: &str) -> bool {
    variant_named(name).is_some()
}

/// Each symbol's constant, memoized (0: none).
pub static CONSTANT_OF: SymbolMemo = SymbolMemo::new();

/// Every constant's symbol and slot, interned on the first whole-tier walk.
static ALL: OnceLock<Box<[(Symbol, Constant)]>> = OnceLock::new();

/// Whether `key` is a constant.
// Cost: O(1).
#[inline]
pub fn contains(key: Symbol) -> bool {
    key.flags() & crate::symbol::flags::BUILTIN_ENUM_CONST != 0
}

// Cost: O(1) after the first call, which interns every constant's name.
pub fn all() -> &'static [(Symbol, Constant)] {
    ALL.get_or_init(|| {
        let mut out = Vec::new();
        for (enum_index, e) in ENUMS.iter().enumerate() {
            out.push((
                Symbol::intern(e.name),
                Constant {
                    enum_index,
                    slot: 0,
                },
            ));
            for (v, (variant, _)) in e.variants.iter().enumerate() {
                let c = Constant {
                    enum_index,
                    slot: v + 1,
                };
                out.push((Symbol::intern(variant), c));
                out.push((Symbol::intern(&format!("{}::{variant}", e.name)), c));
            }
        }
        out.into_boxed_slice()
    })
}

/// Every constant's symbol (interning them all on the first call).
// Cost: O(1) to create; walking it is O(C), C = constants.
pub fn keys() -> impl Iterator<Item = &'static Symbol> {
    all().iter().map(|(sym, _)| sym)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn variant_names_are_unique_across_the_core_enums() {
        let mut seen = std::collections::HashSet::new();
        for e in ENUMS {
            assert!(e.variants.len() < SLOTS_PER_ENUM, "{}", e.name);
            assert!(seen.insert(e.name), "{}", e.name);
            for (variant, _) in e.variants {
                assert!(seen.insert(*variant), "{variant} is not unique");
            }
        }
    }

    #[test]
    fn every_spelling_names_its_constant() {
        for (e, en) in ENUMS.iter().enumerate() {
            assert_eq!(
                constant(en.name),
                Some(Constant {
                    enum_index: e,
                    slot: 0
                })
            );
            for (v, (variant, _)) in en.variants.iter().enumerate() {
                let c = Some(Constant {
                    enum_index: e,
                    slot: v + 1,
                });
                assert_eq!(constant(variant), c, "{variant}");
                assert_eq!(constant(&format!("{}::{variant}", en.name)), c);
            }
        }
        for name in [
            "less",
            "Order::",
            "Order::Nope",
            "Nope::Less",
            "SIGNOPE",
            "Ordered",
        ] {
            assert_eq!(constant(name), None, "{name}");
        }
        assert_eq!(
            keys().count(),
            ENUMS.len() + 2 * ENUMS.iter().map(|e| e.variants.len()).sum::<usize>()
        );
    }
}
