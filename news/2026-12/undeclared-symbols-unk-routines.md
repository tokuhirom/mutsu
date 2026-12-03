# X::Undeclared::Symbols carries unk_routines and every suggestion

The exception for undeclared routines and bareword terms now carries rakudo's attribute hashes for every name it reports (#20069):

```raku
try EVAL q[Foo; zyzzyx()];
say $!.unk_routines;         # {Foo => (1), zyzzyx => (1)}
say $!.routine_suggestion;   # {zyzzyx => ()}
say $!.type_suggestion;      # {Foo => ()}
say $!.unk_types;            # {}
```

- **`unk_routines`** maps each name to the line of its last use.
- **The suggestions** go to `routine_suggestion` for a name that reads as a routine and to `type_suggestion` for one that may be a type. rakudo's `unresolved-symbol-exceptions` splits them the same way.
- **`unk_types` and `post_types`** are empty hashes.

Before, `unk_routines` and `unk_types` were missing, and `routine_suggestion` covered one name at most. The report is still built in one place (`undeclared_routines_report`), which now fills the attributes from the same entries as the message.
