# A mixin's `can`, `does` and `isa` are method-table rows

`.can`, `.does` and `.isa` on a value with a role mixed in (`42 but R`) used to be answered by three name arms of the mixin dispatch. They are now `Mu`'s rows, flagged `MIXIN_SELF`. The mixin dispatch asks the table for those rows before it delegates a call to the value the roles are mixed into (ADR-11276 §9.233).
