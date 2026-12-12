# An inherited method TWEAK runs once per class

A `TWEAK` declared as a `method` rather than a `submethod` is inherited, and
rakudo's construction plan looks it up on every class of the MRO. mutsu now
does the same: `class P { method TWEAK { ... } }; class Q is P {}; Q.new`
runs the TWEAK twice, once for `P` and once for `Q`, and so do a role pun
inherited as a parent (`class C is R`) and a role-composed method TWEAK in a
subclass. A `submethod TWEAK` is still run only for its own class. The same
rule for an inherited `method BUILD` is tracked in #21182. (#20791)
