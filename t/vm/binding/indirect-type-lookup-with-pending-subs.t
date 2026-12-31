use Test;

# `::($name)` registers the subs a module left to be registered at their first
# use, when the name goes through that module. A lookup that finds nothing to
# register must leave the program as it was.

plan 13;

package Late {
    our sub greet($n) { "hello $n" }
    our sub twice($n) { $n * 2 }
    class Inner { method v { 'inner' } }
    our proto sub pick(|) {*}
    multi sub pick(Int) { 'int' }
    multi sub pick(Str) { 'str' }
}
role Maybe[::T = Any] {
    method some($v) { "some $v" }
    method none { 'none' }
}
class Conc::Maybe does Maybe { method some($v) { "conc $v" } }
class Conc::Either { method some($v) { "either $v" } }

# The same method called again after each lookup of a type.
my @got;
for ^6 -> $i {
    my $name = $i %% 2 ?? 'Conc::Maybe' !! 'Conc::Either';
    my \type = ::($name);
    @got.push: type.some($i);
    @got.push: Maybe.some($i);
    @got.push: Maybe.none;
}
is @got[0, 3, 6, 9].join(','), 'conc 0,either 1,conc 2,either 3', 'the type each name stands for';
is @got[1, 4, 7, 10].join(','), 'some 0,some 1,some 2,some 3', 'a role method in between';
is @got[2, 5, 8].join(','), 'none,none,none', 'and one without arguments';

is ::('Late::Inner').v, 'inner', 'a class of the package';
is ::('&Late::greet')('x'), 'hello x', 'a sub of the package by its name';
is Late::twice(4), 8, 'another one, called after the lookup';
is Late::pick(1), 'int', 'a multi candidate';
is ::('&Late::pick')('a'), 'str', 'and one through the looked-up routine';
nok ::('Late::Nothing').defined, 'a name the package does not have';
is Late::greet('y'), 'hello y', 'the sub is still there after that';

# A class made while the program runs is seen by the next lookup.
EVAL 'class Conc::New { method some($v) { "new $v" } }; our $made = Conc::New';
my @more;
for ^3 { @more.push: ::('Conc::Maybe').some($_) }
is @more.join(','), 'conc 0,conc 1,conc 2', 'lookups after an EVAL that declared a class';

# A method added later is found although the lookups kept their plans.
class Grow { method a { 'a' } }
my @seen;
for ^4 -> $i {
    Grow.^add_method('b', method { 'b' }) if $i == 2;
    @seen.push: ::('Grow').a;
    @seen.push: (try ::('Grow').b) // 'no';
}
is @seen.join(','), 'a,no,a,no,a,b,a,b', 'a method added between two lookups';

# From another thread.
my @p = (^3).map: -> $n { start { (^5).map({ ::('Conc::Maybe').some($n) }).unique.join('|') } };
is (await @p).join(','), 'conc 0,conc 1,conc 2', 'lookups in several threads';
