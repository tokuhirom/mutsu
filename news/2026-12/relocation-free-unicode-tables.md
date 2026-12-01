# Unicode string tables no longer cost page faults at start-up

Every `mutsu` process paid for its `&'static str` tables before running a
line. In a position-independent executable, each `&str` stored in a static
table is a pointer the dynamic loader relocates at start-up. The pages
holding those pointers are written, so every one of them is a copy-on-write
page fault, whether the table is ever read or not. mutsu's `.data.rel.ro` was
1.6 MB, and 57% of it was `&str` pairs. Relocating it accounted for roughly
1.5 ms of a start-up on the 4-core dev container (#19798).

The new `PackedStrs` type (`src/packed_strs.rs`) stores a string table as one
string plus `u32` end offsets, so a table costs two relocations however long
it is. The first tables converted:

- the Unicode `Age` runs, which now name their version by a `u8` index into
  the 29 distinct values;
- the CLDR emoji short-name table (names and emoji as two `PackedStrs`; its
  generator writes the new form);
- the Unicode block names and block value aliases.

`.data.rel.ro` shrank by 171 KB (10.6%). `mutsu --version` takes ~55 fewer
minor page faults and `say "hello"` ~105 fewer. PIE, RELRO and every
hardening flag are unchanged.
