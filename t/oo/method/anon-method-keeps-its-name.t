use v6;
use Test;

# `anon method m` installs nothing, and the method knows its name.

plan 11;

my $m = anon method m() { &?ROUTINE.name };
is $m.name, 'm', 'the name of an anon method';
is $m(3), 'm', '&?ROUTINE knows it';
is (anon method plain { 1 }).name, 'plain', 'without a signature';
is (anon submethod sub-m($x) { $x }).name, 'sub-m', 'a submethod';
is (anon method ($x) { $x }).name, '', 'without a name';
is (anon method don't-stop() { }).name, "don't-stop", 'a name with an apostrophe';

class P { method greet { 'P' } }
class C is P { method greet { 'C' } }
my $next = anon method greet(C:) { callsame() };
is $next(C.new), 'P', 'callsame finds the next method by the name';

class Bare { }
my $added = anon method shout() { 'shouted ' ~ &?ROUTINE.name };
Bare.^add_method('loud', $added);
is Bare.new.loud, 'shouted shout', 'added under another name';
throws-like { EVAL 'class Q { anon method hidden { } }; Q.hidden' }, X::Method::NotFound,
    'the class gets no method';

my $tree = Q[anon method m ($x) { 1 }].AST;
like $tree.gist, /'scope' \s+ '=> "anon"'/, 'the tree has the scope';
is EVAL($tree).name, 'm', 'and gives the name back';
