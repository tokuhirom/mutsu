# `CORE::` lists more of the setting's routines, and `&bag` is a routine

Rakudo's `CORE::` holds every routine of the setting as `&name`: 233
plain-named ones in rakudo 2026.11. mutsu's listed only two of the tables
its built-in routines live in (276 keys in all, against rakudo's 721). The "Did you mean"
suggestions walked the same short list, so `bar()` could not suggest `bag`
(#20079).

```raku
say CORE::.keys.elems;      # 331 (before: 276)
say &bag(1, 1, 2);          # Bag(1(2) 2) (before: &bag was Nil)
say (1, 2).map(&gist);      # (1 2)
try EVAL q[bar()]; say $!.message;
# Undeclared routine:
#     bar used at line 1. Did you mean 'VAR', 'bag'?
```

`CORE::`, `SETTING::` and the suggestion walk now read one list
(`setting_routine_names::core_routine_names`). It holds mutsu's built-in
routines, plus every routine of rakudo's setting that mutsu provides under
the same name, taken from the generated rakudo core sub names. The value
routines that mutsu answered as builtins but could not hand out as `&name`
can now be taken as values: `bag`, `mix`, `set`, `pair`, `hash`, `item`,
`list`, `slip`, `kv`, `gist`, `zip`, `cross`, `chrs`, `expmod`, `log10`,
`log2`, `lsb`, `msb`, `await` and `srand`. That brings 199 of the 233. The
rest are control-flow forms, atomics and MOP forms that need their own work
(#20164).
