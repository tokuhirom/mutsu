//! The routines rakudo's setting declares (#20079): its `CORE::` names with
//! the `&` sigil, the operators left out. This is reference data from rakudo
//! 2026.11 (`CORE::.keys.grep(*.starts-with('&'))`). It says which names are
//! rakudo routines. Whether mutsu provides one is asked separately
//! ([`provided_setting_routines`]).

/// The plain-named routines of rakudo's setting.
pub(crate) const SETTING_ROUTINE_NAMES: &[&str] = &[
    "DEFINITE", "DYNAMIC-FALLBACK", "EVAL", "EVALFILE", "HOW", "NYI", "REPR", "RUN-MAIN", "VAR",
    "WHAT", "WHERE", "WHICH", "WHO", "abs", "acos", "acosec", "acosech", "acosh", "acotan",
    "acotanh", "all", "any", "append", "asec", "asech", "asin", "asinh", "atan", "atan2", "atanh",
    "atomic-add-fetch", "atomic-assign", "atomic-dec-fetch", "atomic-fetch", "atomic-fetch-add",
    "atomic-fetch-dec", "atomic-fetch-inc", "atomic-fetch-sub", "atomic-inc-fetch",
    "atomic-sub-fetch", "await", "bag", "cache", "callframe", "callsame", "callwith", "cas",
    "categorize", "ceiling", "chars", "chdir", "chmod", "chomp", "chop", "chown", "chr", "chrs",
    "cis", "classify", "close", "comb", "combinations", "copy", "cos", "cosec", "cosech", "cosh",
    "cotan", "cotanh", "cross", "deepmap", "defined", "die", "dir", "done", "duckmap", "elems",
    "emit", "end", "exit", "exp", "expmod", "fail", "fc", "first", "flat", "flip", "floor",
    "full-barrier", "get", "getc", "gist", "goto", "grep", "hash", "head", "index", "indices",
    "indir", "is-prime", "item", "join", "keys", "kv", "last", "lastcall", "lc", "leave", "lines",
    "link", "list", "log", "log10", "log2", "lsb", "make", "map", "max", "min", "minmax", "mix",
    "mkdir", "move", "msb", "next", "nextcallee", "nextsame", "nextwith", "nodemap", "none", "not",
    "note", "one", "open", "ord", "ords", "pair", "pairs", "parse-base", "parse-names",
    "permutations", "pick", "pop", "prepend", "print", "printf", "proceed", "produce", "prompt",
    "push", "put", "rand", "redo", "reduce", "rename", "repeated", "repl", "return", "return-rw",
    "reverse", "rindex", "rmdir", "roll", "roots", "rotate", "round", "roundrobin", "run",
    "samecase", "samemark", "samewith", "say", "sec", "sech", "set", "shell", "shift", "sign",
    "signal", "sin", "sinh", "skip", "sleep", "sleep-timer", "sleep-until", "slip", "slurp", "so",
    "sort", "splice", "split", "sprintf", "spurt", "sqrt", "squish", "srand", "subbuf-rw",
    "substr", "substr-rw", "succeed", "sum", "symlink", "tail", "take", "take-rw", "tan", "tanh",
    "tc", "tclc", "trim", "trim-leading", "trim-trailing", "truncate", "uc", "undefine",
    "unimatch", "uniname", "uninames", "uniparse", "uniprop", "uniprops", "unique", "unival",
    "univals", "unlink", "unpolar", "unshift", "val", "values", "warn", "wordcase", "words", "zip",
];

/// The setting routines mutsu provides under their rakudo name: those the
/// undeclared-routine check knows as core routines. The "Did you mean"
/// suggestions walk them, as rakudo's walk reaches its setting.
// Cost: O(n) once per process, n = setting routine names.
pub(crate) fn provided_setting_routines() -> &'static [&'static str] {
    static NAMES: std::sync::OnceLock<Vec<&'static str>> = std::sync::OnceLock::new();
    NAMES.get_or_init(|| {
        SETTING_ROUTINE_NAMES
            .iter()
            .copied()
            .filter(|name| crate::runtime::undeclared_routines::is_core_routine_name(name))
            .collect()
    })
}
