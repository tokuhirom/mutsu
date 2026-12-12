use Test;

# Assigning through a sigilless parameter bound to a typed Array/Hash is a
# STORE into that aggregate: each element is checked against its element type
# before the contents are replaced, and the aggregate itself is never checked
# against the element type (#20802).

plan 12;

my Int @t = 1, 2;
sub tf(\v) { v = "no" }
throws-like { tf(@t) }, X::TypeCheck::Assignment, 'failed element store throws';
is-deeply @t.List, (1, 2), 'a failed store leaves the array unchanged';

sub tg(\v) { v = 3, 4 }
tg(@t);
is-deeply @t.List, (3, 4), 'a well-typed list store replaces the contents';

sub tone(\v) { v = 5 }
tone(@t);
is-deeply @t.List, (5,), 'a single well-typed value is stored';

my Int %h = a => 1;
sub th(\v) { v = (b => "no") }
throws-like { th(%h) }, X::TypeCheck::Assignment, 'failed hash value store throws';
is %h.sort.join(","), "a\t1", 'a failed store leaves the hash unchanged';

sub th2(\v) { v = (b => 2) }
th2(%h);
is %h.sort.join(","), "b\t2", 'a well-typed hash store replaces the contents';

sub relay(\v) { inner(v) }
sub inner(\q) { q = "bad" }
throws-like { relay(@t) }, X::TypeCheck::Assignment, 'relayed sigilless store is checked';
is-deeply @t.List, (5,), 'relayed failed store leaves the array unchanged';

sub inner-ok(\q) { q = 1, 2, 3 }
sub relay-ok(\v) { inner-ok(v) }
relay-ok(@t);
is-deeply @t.List, (1, 2, 3), 'relayed well-typed store';

my Int $x = 1;
sub ts(\v) { v = "s" }
throws-like { ts($x) }, X::TypeCheck::Assignment, 'a typed scalar source still constrains the alias';
is $x, 1, 'the scalar is unchanged';
