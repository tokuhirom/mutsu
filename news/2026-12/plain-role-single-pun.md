# A plain role has one pun

`R.^pun`, `R.new` and `R.bless` on a plain role now reach the same persistent
pun class that a method called on the role (`R.m`) and `class C is R` already
used, so `R.new.WHAT === R.^pun === R.m` holds as in rakudo (#20789). The
transient class registered under the role's own name, and the role-marked
mixin value that `R.new` used to return, are no longer used for a plain role.
A role group without a zero-parameter candidate, and a stub role, keep the old
path.

The pun is keyed by the role's declaration, so two `my role R` declarations
pun to two classes. `R.new` runs the role body once instead of twice.

Two bugs this exposed are fixed too. An element store through an accessor onto
an object whose `AT-KEY` is a `handles` forwarder (`$o.conv{Int} = &f`) now
reaches the delegate, as the variable-rooted store did. And `Mu.Str` on an
instance of a type with a storage name (a lexical class, a pun) shows the
user-facing name (`K<19>`, not the mangled storage name).
