use Test;

# `$obj.attr<k> = v` through a plain generated accessor of a `%` attribute
# stores into the attribute's own Hash, with the element type checks of the
# general path. Each shape runs in a loop so the in-place lane is the one
# that serves it after the first call.

plan 14;

role Node { }
class Leaf does Node { has $.n }

class Plain { has %.h }
class Typed { has Node %.kids }
class IntTyped { has Int %.counts }

my $p = Plain.new;
$p.h{"k$_"} = $_ for ^50;
is $p.h.elems, 50, 'untyped hash attribute takes every store';
is $p.h<k7>, 7, 'stored value reads back';

$p.h<k7> = 'seven' for ^3;
is $p.h<k7>, 'seven', 'an existing key is overwritten';

my $t = Typed.new;
$t.kids{"c$_"} = Leaf.new(n => $_) for ^20;
is $t.kids.elems, 20, 'role-typed hash attribute takes instances of a class doing it';
is $t.kids<c3>.n, 3, 'stored instance reads back';

throws-like { $t.kids<bad> = 42 }, X::TypeCheck,
    'a value of the wrong type is still refused';
nok $t.kids<bad>:exists, 'the refused store left no key';

my $c = IntTyped.new;
$c.counts{"x$_"} = $_ for ^20;
is $c.counts<x19>, 19, 'Int-typed hash attribute';
throws-like { $c.counts<y> = 'str' }, X::TypeCheck, 'Int-typed refuses a Str';

# A `:=` alias of the attribute sees the stores (one container).
my $q = Plain.new;
my %alias := $q.h;
$q.h<a> = 1 for ^5;
is %alias<a>, 1, 'a bound alias of the attribute sees the element store';

# Nil resets the element to the container's default, through the general path.
$q.h<a> = Nil;
ok $q.h<a> === Any, 'Nil stores the default (Any)';

# An accessor overridden by a method returning a fresh hash takes no store.
class Copy { has %.h; method h { my %c = %!h; %c } }
my $cp = Copy.new(h => { a => 1 });
$cp.h<a> = 99 for ^5;
is $cp.h<a>, 1, 'an overriding method returning a copy does not write the attribute';

# Through the topic.
my @objs = Plain.new xx 3;
for ^5 { for @objs { .h<z> = 'zed' } }
is @objs.map(*.h<z>).join(','), 'zed,zed,zed', 'store through the topic';

# The assignment's value is the stored value.
my $r = ($p.h<new> = 'v');
is $r, 'v', 'the assignment returns the stored value';
