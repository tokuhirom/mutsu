# A role body's subs keep apart per class when the role comes through another role

`role R { my $c = 0; sub add($n) { ... $c ... }; method m { add(1) } }` gives
each class doing `R` its own `$c`, and its own `add` over it. When the class did
a role that does `R` (`role Q[$p] does R { }`), all of them shared one `add`,
over the variables of the class composed last. The methods hid that until they
were compiled, after some 200 calls: a closure in `add` then counted in another
class's `$c`. A class with an `add` of its own was called by the role's methods.
