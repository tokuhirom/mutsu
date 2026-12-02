# `use` no longer copies every built-in class name

Every `use` diffs the registry's class table before and after the load, to
find the classes the module declared (#19821). It did so by copying every
visible class name into a SipHash set first, about 1,000 built-in catalogue
rows included, and walking them all again afterwards. The snapshot is now a
copy of the table itself, which costs a reference-count bump per table, and
`ClassTable::keys_added_since` reads a catalogue row only where the earlier
copy had hidden it.

Loading `Test` also registers CORE's `role X::Comp`, whose attribute
defaults are handed to every class that already composed it, including the
~160 built-in `X::Comp::*` exception classes. Each of those was copied out of
the catalogue and had its name interned, although none has an attribute to
receive. Such a class is now left alone.

On a non-incremental release build, `mutsu -e 'use Test'` drops from 34.7M
to 31.7M instructions (-8.6%).
