# A light call with a sigilless parameter stops re-interning names

Three per-call costs on the positional-light path for a sigilless parameter
(`sub jsonify(\obj)`) did work the caller already had the answer to:

- the `__mutsu_sigilless_readonly::` mark raised its latches through
  `note_env_key`, which strips the prefix off the key and interns the name
  again; it now raises them from the name's symbol (`note_sigilless_readonly_name`);
- `WrapVarRef`'s outer-store probe passed no symbol to `unit_lexical_slot`, so
  the lexical-sub probe interned the name;
- a parameter bound to the caller's `$_` collected every final value into a
  fresh `Vec` and compared it structurally at exit; unchanged parameters are
  now dropped at collection, after a bit-identity test, so the common call
  allocates nothing, and the parameter's slot comes from `param_local_slots`
  instead of a by-name search of the frame's locals.

On `bench-json-fast-encode` (release builds): 533.4M → 526.1M instructions on
the JIT row (−1.4%), allocations 229,023 → 224,712 (−1.9%).
