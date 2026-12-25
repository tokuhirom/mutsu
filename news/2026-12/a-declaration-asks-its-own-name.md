# A declaration asks its own name for leftover metadata

`my $x = …` clears what an earlier declaration of the same name recorded: a
`:=` alias, a sigilless readonly mark, an `is default(...)`. Once a loaded
module had made any such record, every declaration in the program looked up
three keys to find that its own name had none.

The name's symbol now carries one bit, "some such key was made for this name",
so one load answers all three (#18020, ADR-23783).
