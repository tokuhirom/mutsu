# A payload subclass's own iteration is one receiver-state rule

An `is Range` or `is Seq` subclass that declares its own `iterator` or `list`
answers `join`, `list`, `Array` and their kin from them. The VM's native
entry checked this with two gates of its own, and only for calls with no
arguments. The check is now part of the receiver-state rule that every native
entry asks first (`receiver_step::general_entry_owns`), at any arity
(ADR-11276 §9.217). The answers are unchanged.
