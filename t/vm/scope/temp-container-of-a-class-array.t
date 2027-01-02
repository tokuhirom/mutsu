# `temp` of an Array or a Hash of a package gives back that package's variable,
# and leaves one of the same name elsewhere alone.
use lib 't/lib';
use Test;
use TempPackageHashA;
use TempPackageHashB;

plan 23;

our @v = 1, 2;
our %h = a => 1;

class A { our @v = 30, 31; our sub os { temp @v = 81, 82; "@v[]" } }
is A::os(), '81 82', 'our array of a class, in an our sub';
is-deeply @v, [1, 2], "... the program's is untouched";
is-deeply @A::v, [30, 31], '... and its own is back';
is A::os(), '81 82', '... and again';

module B { our %h = b => 2; our sub os { temp %h = c => 3; %h.raku } }
is B::os(), '{:c(3)}', 'our hash of a module';
is-deeply %h, {a => 1}, "... the program's is untouched";
is-deeply %B::h, {b => 2}, '... and its own is back';

class C { my @v = 30, 31; method os { temp @v = 81, 82; "@v[]" }; method r { "@v[]" } }
is C.os, '81 82', 'my array of a class, in a method';
is-deeply @v, [1, 2], "... the program's is untouched";
is C.r, '30 31', '... and its own is back';

role R { my %h = b => 2; method os { temp %h = c => 3; %h.raku }; method r { %h.raku } }
class D does R { }
is D.os, '{:c(3)}', 'my hash of a role';
is-deeply %h, {a => 1}, "... the program's is untouched";
is D.r, '{:b(2)}', '... and its own is back';

class E { our @v = 30, 31; our sub os { { let @v = 81, 82; Nil }; "@v[]" } }
is E::os(), '30 31', 'let in a class';
is-deeply @v, [1, 2], "... the program's is untouched";

class F { our @v = 30, 31; our sub os { temp @v = 81, 82; in() }; sub in { "@v[]" } }
is F::os(), '81 82', 'a sub called meanwhile sees the value';
is-deeply @F::v, [30, 31], '... and its own is back';

class G { our sub os { temp @v = 81, 82; in() }; sub in { "@v[]" } }
is G::os(), '81 82', "the program's array, from a class";
is-deeply @v, [1, 2], '... is back';

add-b;
my $before = show-a;
is with-temp(), 78, 'temp of the hash of a module';
is show-a(), $before, "... leaves another module's of that name alone";
is show-b(), '(my Int % = :a(1))', '... and its own is back';
is-deeply %h, {a => 1}, "... and the program's too";
