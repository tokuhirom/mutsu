use Test;

# The argument of an attribute's `is default(...)` is evaluated once, when the
# class is composed, and every instance starts with that very value (#23043).

plan 8;

my @seen;
class Counted { has $.a is default(do { @seen.push('x'); 1 }) }
Counted.new for ^3;
is Counted.new.a, 1, 'an instance starts with the default';
cmp-ok @seen.elems, '<=', 1, 'constructing instances does not evaluate the argument again';

class Shared { has $.a is default([]) }
ok Shared.new.a === Shared.new.a, 'instances share the default object';

class Child is Shared { }
ok Child.new.a === Shared.new.a, 'an instance of a subclass shares it too';

class WithBuild { has $.a is default([]); submethod BUILD { } }
ok WithBuild.new.a === WithBuild.new.a, 'a class with a BUILD too';

class Reset { has $.a is rw is default([]) }
my $r = Reset.new(a => 3);
$r.a = Nil;
ok $r.a === Reset.new.a, 'assigning Nil restores the same object';

class Typed { has Int $.n is rw is default(5) }
my $t = Typed.new;
$t.n = 9;
is Typed.new.n, 5, 'changing one instance leaves the next one alone';

class Initialized { has $.a is default(1) = [] }
nok Initialized.new.a === Initialized.new.a, 'an `= value` initializer still runs per instance';
