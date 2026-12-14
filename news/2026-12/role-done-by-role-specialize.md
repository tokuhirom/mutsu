# A role done by another role runs its HOW's `specialize`

When a class does role `T`, and `T` does role `G`, a `specialize` method mixed
into `G`'s HOW now runs for the class too, as in rakudo. Before, it ran only
when the class did `G` directly. AttrX::Mooish relies on this: an `is mooish`
attribute in a role that reaches the class through another role failed with
"No such method 'setup-attr-helpers'". Vikna::Events loads again (#21793).
