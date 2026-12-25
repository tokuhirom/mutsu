use Test;

plan 46;

# A closure in a variable whose body calls methods, subscripts a captured
# aggregate or interpolates.

class P {
    has $.n is rw;
    has @.log;
    method add($x) { $!n + $x }
    method nm(:$k = 7) { $k }
    method bump() { $!n++; self }
    method caller-topic() { CALLER::<$_> }
    method set-rw($x is rw) { $x = 42 }
    method boom() { die 'boom ' ~ $!n }
}
class Q is P { method add($x) { 'Q' ~ callsame } }

sub twice(&f, |c) { f(|c); f(|c) }

# receivers that are parameters
my &chars = -> $s { $s.chars };
is chars('abc'), 3, 'a built-in on a Str';
is chars('abcd'), 4, '... again';
is chars(12345), 5, '... on an Int at the same site';
is chars('ab'), 2, '... and back';
dies-ok { chars(P.new(n => 1)); (-> $s { $s.no-such })(P.new) }, 'an unknown method dies';
my &n = -> $o { $o.n };
is n(P.new(n => $_)), $_, "an accessor ($_)" for 1..3;
my &add = -> $o, $x { $o.add($x) };
is add(P.new(n => 1), 2), 3, 'a method with an argument';
is add(Q.new(n => 1), 2), 'Q3', '... of a subclass, with callsame';
is add(P.new(n => 5), 2), 7, '... and back';
my &nm = -> $o { $o.nm(k => 3) };
is nm(P.new), 3, 'a named argument';
is nm(P.new), 3, '... again';
my &nmd = -> $o { $o.nm };
is nmd(P.new), 7, 'an omitted named argument';
my &chain = -> $o { $o.bump.n.abs };
my $p = P.new(n => -5);
is chain($p), 4, 'a chain of calls';
is chain($p), 3, '... again';
is $p.n, -3, '... acts on the object';

# the caller has a variable of the parameter's name
{
    my $o = 'outer';
    is n(P.new(n => 9)), 9, 'the caller has a variable of the same name';
    is $o, 'outer', '... which stays';
}

# a method that changes its receiver
my &push-it = -> @a, $x { @a.push($x); @a.elems };
my @list = 1, 2;
is push-it(@list, 3), 3, 'push on an array parameter';
is-deeply @list, [1, 2, 3], '... reaches the array';
my &push-s = -> $a, $x { $a.push($x).elems };
is push-s(@list, 4), 4, 'push on a scalar parameter';
is-deeply @list, [1, 2, 3, 4], '... reaches the array';

# captured receivers and arguments
my $obj = P.new(n => 10);
my &cap = -> $x { $obj.add($x) };
is cap(1), 11, 'a captured receiver';
$obj = P.new(n => 20);
is cap(1), 21, '... after an assignment';
my @c = 1, 2, 3;
my &elems = { @c.elems };
is elems(), 3, 'a captured array';
@c.push(4);
is elems(), 4, '... after a push';
my &grow = -> $x { @c.push($x) };
grow(5); grow(6);
is-deeply @c, [1, 2, 3, 4, 5, 6], 'push on a captured array';
my $k = 2;
my &setk = -> $o { $o.set-rw($k) };
setk(P.new);
is $k, 42, 'an is rw parameter binds the captured argument';
$k = 0; setk(P.new);
is $k, 42, '... again';

# the topic
my &t = { .chars };
is t('abc') + t('abcde'), 8, 'a method on the topic';
my &tn = { .n };
is tn(P.new(n => 4)) + tn(P.new(n => 5)), 9, '... of a class';
$_ = 'mine';
is tn(P.new(n => 4)), 4, 'the topic of the caller';
is $_, 'mine', '... stays';

# a lexical of the same name as the parameter, captured by nothing
my &inner = -> $s { my $l = $s.chars; $l + $s.uc.chars };
is inner('abc') + inner('ab'), 10, 'a method in a declaration';

# errors
my &boom = -> $o { $o.boom };
throws-like { boom(P.new(n => 3)) }, X::AdHoc, message => 'boom 3', 'a method that dies';
is (try { boom(P.new(n => 3)) }) // 'caught', 'caught', '... is caught';
is n(P.new(n => 1)), 1, '... and the next call is fine';

# subscripts and interpolation
my @a = 1, 2, 3; my %h = a => 1, b => 2;
my &at = -> $i { @a[$i] };
is at(0) + at(2), 4, 'an element of a captured array';
at(1) = 20;
is-deeply @a, [1, 20, 3], '... is its container';
my &key = -> $k { %h{$k} };
is key('a') + key('b'), 3, 'a value of a captured hash';
key('c') = 5;
is %h<c>, 5, '... is its container';
nok key('zz').defined, 'a missing key';
nok %h<zz>:exists, '... stays missing';
my &ang = -> $x { "<$x>" };
is ang(1) ~ ang("b") ~ ang(1.5), '<1><b><1.5>', 'interpolation';
my &strm = -> $o { "n={$o.n} $o.n()" };
is strm(P.new(n => 2)), 'n=2 2', '... of a method call';
