use Test;

plan 41;

# `FALLBACK` answers a call of a method that the class does not have, asked
# repeatedly so that a remembered answer is looked at too.

sub thrice(&f) { f(); f(); f() }
class F {
    has $.known = 'k';
    method FALLBACK($name, *@args, *%named) { "{$name}(@args[]){ %named.sort.map({ .key ~ '=' ~ .value }) }" }
    method own($x = 0) { "own$x" }
}
my $f = F.new;

is thrice({ $f.zork }), 'zork()', 'no argument';
is thrice({ $f.zork(1, 2) }), 'zork(1 2)', 'positional arguments';
is thrice({ $f.zork(:a(1)) }), 'zork()a=1', 'a named argument';
is thrice({ $f.zork(1, :a(2), :b(3)) }), 'zork(1)a=2 b=3', 'both';
my $x = 5;
is thrice({ $f.zork($x) }), 'zork(5)', 'a variable';
my @a = 1, 2;
is thrice({ $f.zork(|@a) }), 'zork(1 2)', 'a slip';
is thrice({ $f.known }), 'k', 'an accessor is found';
is thrice({ $f.own }), 'own0', 'and a method';
is thrice({ $f.own(3) }), 'own3', 'with an argument';
ok thrice({ $f.gist }).starts-with('F.new'), 'a method of Mu';
is thrice({ $f.defined }), True, '.defined';
is thrice({ $f.isa(F) }), True, '.isa';
is thrice({ $f."zork"(1) }), 'zork(1)', 'a quoted name';
my $name = 'dyn';
is thrice({ $f."$name"() }), 'dyn()', 'a name in a variable';
is thrice({ F.new.zork }), 'zork()', 'on an expression';
is thrice({ $_ = $f; .zork }), 'zork()', 'on the topic';
is thrice({ F.zork }), 'zork()', 'on the type object';
is ($f.aa, $f.bb, $f.aa).join('|'), 'aa()|bb()|aa()', 'two names';
is thrice({ $f.sort-of('x') }), 'sort-of(x)', 'a Str argument';

# -- What FALLBACK takes and does

class One { method FALLBACK($name, $x) { "$name-$x" } }
my $one = One.new;
is thrice({ $one.zork(7) }), 'zork-7', 'a plain parameter';
dies-ok { $one.zork }, 'too few arguments';
is thrice({ $one.zork(8) }), 'zork-8', 'and it goes on working';
is thrice({ ($one.zork(any(1, 2)) eq 'zork-2').so }), True, 'a Junction threads over a plain parameter';
class Ret { method FALLBACK($name, |c) { return c.elems if $name eq 'count'; die "no $name" } }
is thrice({ Ret.new.count(1, 2, 3) }), 3, '`return` in it';
is thrice({ (try Ret.new.other) // $!.message }), 'no other', 'an exception from it';
class Self { has $.n = 3; method FALLBACK($name) { "$name$.n" } }
is thrice({ Self.new(n => 4).get }), 'get4', 'the invocant';

# -- Inheritance

class Child is F { method mine() { 'mine' } }
my $c = Child.new;
is thrice({ $c.zork }), 'zork()', 'inherited';
is thrice({ $c.mine }), 'mine', 'next to a method of the child';
is thrice({ $f.mine }), 'mine()', 'which the parent has not';
role R { method FALLBACK($name) { "role $name" } }
class WithR does R { }
is thrice({ WithR.new.zork }), 'role zork', 'from a role';
multi sub show($n) { $n }
class Multi { multi method FALLBACK($n, Int $i) { "int$i" }; multi method FALLBACK($n, Str $s) { "str$s" } }
is thrice({ Multi.new.a(1) ~ Multi.new.a('s') }), 'int1strs', 'multi candidates';
class Private { method FALLBACK($n) { "fb $n" }; method !hidden() { 'hidden' }; method ask() { self!hidden } }
is thrice({ Private.new.hidden }), 'fb hidden', 'a private method is not found from outside';
is thrice({ Private.new.ask }), 'hidden', 'and is from inside';
class Inner { method zork() { 'inner' } }
class Delegates { has $.i handles * = Inner.new; method FALLBACK($n) { "fb $n" } }
is thrice({ Delegates.new.zork }), 'inner', 'a delegate comes first';
is thrice({ Delegates.new.nope }), 'fb nope', 'when it has the method';

# -- A class that changes

is thrice({ $f.later }), 'later()', 'before `^add_method`';
F.^add_method('later', method () { 'added' });
is thrice({ $f.later }), 'added', 'after it';
is thrice({ $c.later }), 'added', 'for a child as well';
my $mixed = F.new but role { method zork() { 'mixed' } };
is thrice({ $mixed.zork }), 'mixed', 'a method that is mixed in';
is thrice({ $mixed.other }), 'other()', 'another one goes to FALLBACK';
is thrice({ $f.zork }), 'zork()', 'the original as before';
