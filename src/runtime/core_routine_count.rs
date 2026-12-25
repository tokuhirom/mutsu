//! The `.count` of the core routines whose signature mutsu does not spell out,
//! which is also how many elements `.map` hands such a routine at a time
//! (#23713, `Interpreter::routine_group`).

/// The core infixes that take any number of operands (`infix:<~>(*@args)`),
/// measured on rakudo 2026.11.
const LIST_INFIXES: [&str; 40] = [
    "&&",
    "&",
    "(&)",
    "(+)",
    "(-)",
    "(.)",
    "(^)",
    "(|)",
    ",",
    "...",
    "//",
    "X",
    "Z",
    "^...",
    "^...^",
    "^",
    "^^",
    "^…",
    "^…^",
    "andthen",
    "but",
    "does",
    "max",
    "min",
    "minmax",
    "notandthen",
    "orelse",
    "xor",
    "|",
    "||",
    "~",
    "…",
    "∖",
    "∩",
    "∪",
    "⊍",
    "⊎",
    "⊖",
    "~<",
    "~>",
];

/// Whether `name` is a core infix that takes any number of operands.
// Cost: O(l), l = number of such infixes.
pub(super) fn is_list_infix(name: &str) -> bool {
    name.strip_prefix("infix:")
        .and_then(|rest| {
            rest.strip_prefix('<')
                .and_then(|op| op.strip_suffix('>'))
                .or_else(|| rest.strip_prefix('«').and_then(|op| op.strip_suffix('»')))
        })
        .is_some_and(|op| LIST_INFIXES.contains(&op))
}
