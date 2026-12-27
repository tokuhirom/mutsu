use Test;
use lib 't/lib';
use QualifiedOurRoutine;
use QualifiedOurRoutineLower;

# An `our` routine is known by its package-qualified name from its declaration
# on, in its file and in every file that loaded its module. A call of it without
# parentheses takes its arguments like a call of a routine declared in the
# scope, whatever term the first one opens with.

module M {
    our $seen = '';
    our sub f(|c) { $seen = c.list.elems ~ '/' ~ c.hash.keys.sort.join(','); 'r' }
    our proto p(|) {*}
    multi p(|c) { $seen = 'p' ~ c.list.elems; 'r' }
    our Str sub typed(|c) { $seen = 't' ~ c.list.elems; 'r' }
    our constant limit = 3;
    our sub items() { 1, 2 }
}

sub ignore(|) { }

my ($r, @l);

plan 52;

# Declared in this file.
$M::seen = '';
M::f [1, 2], 3;
is $M::seen, '2/', 'an array as a statement';
$M::seen = '';
$r = M::f [1, 2], 3;
is $M::seen, '2/', 'an array, assigned';
$M::seen = '';
ignore M::f [1, 2], 3;
is $M::seen, '2/', 'an array in the arguments of another call';
$M::seen = '';
M::f <a b>, 3;
is $M::seen, '2/', 'a word list as a statement';
$M::seen = '';
$r = M::f <a b>, 3;
is $M::seen, '2/', 'a word list, assigned';
$M::seen = '';
ignore M::f <a b>, 3;
is $M::seen, '2/', 'a word list in the arguments of another call';
$M::seen = '';
M::f !True, 2;
is $M::seen, '2/', 'a negation as a statement';
$M::seen = '';
$r = M::f !True, 2;
is $M::seen, '2/', 'a negation, assigned';
$M::seen = '';
ignore M::f !True, 2;
is $M::seen, '2/', 'a negation in the arguments of another call';
$M::seen = '';
M::f not 1;
is $M::seen, '1/', 'a loose negation as a statement';
$M::seen = '';
$r = M::f not 1;
is $M::seen, '1/', 'a loose negation, assigned';
$M::seen = '';
ignore M::f not 1;
is $M::seen, '1/', 'a loose negation in the arguments of another call';
$M::seen = '';
M::f *.abs, 2;
is $M::seen, '2/', 'a whatever code as a statement';
$M::seen = '';
$r = M::f *.abs, 2;
is $M::seen, '2/', 'a whatever code, assigned';
$M::seen = '';
ignore M::f *.abs, 2;
is $M::seen, '2/', 'a whatever code in the arguments of another call';
$M::seen = '';
M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block as a statement';
$M::seen = '';
$r = M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block, assigned';
$M::seen = '';
ignore M::f -> $x { 1 }, 2;
is $M::seen, '2/', 'a pointy block in the arguments of another call';
$M::seen = '';
M::f { 1 }, 2;
is $M::seen, '2/', 'a block as a statement';
$M::seen = '';
$r = M::f { 1 }, 2;
is $M::seen, '2/', 'a block, assigned';
$M::seen = '';
ignore M::f { 1 }, 2;
is $M::seen, '2/', 'a block in the arguments of another call';
$M::seen = '';
M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'a supply block as a statement';
$M::seen = '';
$r = M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'a supply block, assigned';
$M::seen = '';
ignore M::f supply { emit 1 }, x => 2;
is $M::seen, '1/x', 'a supply block in the arguments of another call';
$M::seen = '';
M::f (1, 2), 3;
is $M::seen, '2/', 'a spaced parenthesized list and more as a statement';
$M::seen = '';
$r = M::f (1, 2), 3;
is $M::seen, '2/', 'a spaced parenthesized list and more, assigned';
$M::seen = '';
ignore M::f (1, 2), 3;
is $M::seen, '2/', 'a spaced parenthesized list and more in the arguments of another call';
$M::seen = '';
M::f 1, 2;
is $M::seen, '2/', 'plain values as a statement';
$M::seen = '';
$r = M::f 1, 2;
is $M::seen, '2/', 'plain values, assigned';
$M::seen = '';
ignore M::f 1, 2;
is $M::seen, '2/', 'plain values in the arguments of another call';
$M::seen = '';
M::f my $z = 5, 2;
is $M::seen, '2/', 'a declaration';
$M::seen = '';
M::p [1, 2], 3;
is $M::seen, 'p2', 'an our proto';
$M::seen = '';
M::typed [1, 2], 3;
is $M::seen, 't2', 'an our routine with a return type';

# Declared in a module this file loaded.
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f [1, 2], 3;
is $QualifiedOurRoutine::seen, '2/', 'an array, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f <a b>, 3;
is $QualifiedOurRoutine::seen, '2/', 'a word list, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f !True, 2;
is $QualifiedOurRoutine::seen, '2/', 'a negation, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f not 1;
is $QualifiedOurRoutine::seen, '1/', 'a loose negation, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f *.abs, 2;
is $QualifiedOurRoutine::seen, '2/', 'a whatever code, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f -> $x { 1 }, 2;
is $QualifiedOurRoutine::seen, '2/', 'a pointy block, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f { 1 }, 2;
is $QualifiedOurRoutine::seen, '2/', 'a block, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f supply { emit 1 }, x => 2;
is $QualifiedOurRoutine::seen, '1/x', 'a supply block, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f (1, 2), 3;
is $QualifiedOurRoutine::seen, '2/', 'a spaced parenthesized list and more, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::f 1, 2;
is $QualifiedOurRoutine::seen, '2/', 'plain values, of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::e [1, 2], 3;
is $QualifiedOurRoutine::seen, 'e2', 'an exported our routine by its qualified name';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::p <a b>, 3;
is $QualifiedOurRoutine::seen, 'p2', 'an our proto of a loaded module';
$QualifiedOurRoutine::seen = '';
QualifiedOurRoutine::Nested::h !True, 2;
is $QualifiedOurRoutine::seen, 'h2', 'a routine of a package nested in the module';

# Declared in a module the loaded module loaded.
$QualifiedOurRoutine::Inner::seen = '';
QualifiedOurRoutine::Inner::g [1, 2], x => 3;
is $QualifiedOurRoutine::Inner::seen, '1/x', 'a routine of a module loaded by a loaded module';

# A package with a lowercase name.
$qor::seen = '';
qor::run [1, 2], x => 3;
is $qor::seen, '1/x', 'a routine of a lowercase package';
$qor::seen = '';
qor::run supply { emit 1 }, state => 1, body => -> %s { 2 };
is $qor::seen, '1/body,state', 'a supply block and named arguments';

# What is no routine stays a term.
is M::limit + 1, 4, 'an our constant is still a term';
is QualifiedOurRoutine::limit + 1, 4, 'and so is one of a loaded module';
my @got;
for M::items() -> $x { @got.push($x) }
is @got, [1, 2], 'for keeps its pointy block after a call with parentheses';
