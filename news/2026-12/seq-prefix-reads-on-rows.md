# Which calls read only a prefix of a Seq is registered with their rows

`head`, `first` with no matcher, and `AT-POS`/`EXISTS-POS` pull only the
elements they need from an unreified `Seq` or a lazy list, which is what lets
them answer on an infinite sequence. The VM decided that with method-name
tests in `take_seq_prefix`, `gather_head_bound`, `is_lazy_head_result` and
`pull_pos_method_gather_prefix`. Those calls now ask
`method_table::seq_prefix::prefix_call`, a table registered by the owner a
`Seq` resolves each method to, with a unit test that fails when an entry sits
on an owner a `Seq` never reaches. ADR-21132 slice 3, part of #11276;
behaviour is unchanged.
