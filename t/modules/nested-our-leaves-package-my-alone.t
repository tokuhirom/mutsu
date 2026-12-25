use v6;
use Test;

# A package body's `my` and a nested scope's `our` of the same name are two
# variables: the routines of the body read and write the `my`, those of the
# nested scope the `our` (#23622).

plan 39;

module ScalarMod {
    my $q = 3;
    { our $q = 5 }
    our sub set  { $q = 8 }
    our sub step { $q++; $q += 2 }
    our sub get  { $q }
}
ScalarMod::set();
is ScalarMod::get(), 8, 'a plain store in a sub reaches the my';
is $ScalarMod::q, 5, '... and not the our';
ScalarMod::step();
is ScalarMod::get(), 11, 'so do ++ and +=';
is $ScalarMod::q, 5, '... and not the our';

module ArrayMod {
    my @q = 3, 4;
    { our @q = 5, 6 }
    is-deeply @q, [3, 4], 'module body: the my array after the block';
    our sub add { @q.push: 8 }
    our sub set { @q = 7, 8 }
    our sub get { @q }
}
ArrayMod::add();
is-deeply ArrayMod::get(), [3, 4, 8], 'a push in a sub reaches the my array';
is-deeply @ArrayMod::q, [5, 6], '... and not the our';
ArrayMod::set();
is-deeply ArrayMod::get(), [7, 8], 'so does a list assignment';
is-deeply @ArrayMod::q, [5, 6], '... and not the our';

class ArrayClass {
    my @q = 3, 4;
    { our @q = 5, 6 }
    is-deeply @q, [3, 4], 'class body: the my array after the block';
    method add { @q.push: 8 }
    method get { @q }
}
ArrayClass.add;
is-deeply ArrayClass.get, [3, 4, 8], 'a push in a method reaches the my array';
is-deeply @ArrayClass::q, [5, 6], '... and not the our';

class ArrayAssigned {
    my @q = 3, 4;
    { our @q = 5, 6 }
    @q = 7, 8;
    is-deeply @ArrayAssigned::q, [5, 6], 'a store in the class body leaves the our alone';
    method get { @q }
}
is-deeply ArrayAssigned.get, [7, 8], '... and a method sees it';

module HashMod {
    my %q = a => 3;
    { our %q = b => 5 }
    is-deeply %q, %(a => 3), 'module body: the my hash after the block';
    our sub set { %q<c> = 8 }
    our sub get { %q }
}
HashMod::set();
is-deeply HashMod::get(), %(a => 3, c => 8), 'an element store in a sub reaches the my hash';
is-deeply %HashMod::q, %(b => 5), '... and not the our';

class HashClass {
    my %q = a => 3;
    { our %q = b => 5 }
    is-deeply %q, %(a => 3), 'class body: the my hash after the block';
    method set { %q<c> = 8 }
    method get { %q }
}
HashClass.set;
is-deeply HashClass.get, %(a => 3, c => 8), 'an element store in a method reaches the my hash';
is-deeply %HashClass::q, %(b => 5), '... and not the our';

# Branches and loops.
module BranchMod {
    my @q = 3;
    if 1 { our @q = 5; is-deeply @q, [5], 'the branch sees its our' }
    is-deeply @q, [3], 'module body: the my array after a branch';
    our sub get { @q }
}
is-deeply BranchMod::get(), [3], '... and in a sub';
class BranchClass {
    my @q = 3;
    if 1 { our @q = 5 }
    is-deeply @q, [3], 'class body: the my array after a branch';
    method get { @q }
}
is-deeply BranchClass.get, [3], '... and in a method';
class LoopClass {
    my @q = 3;
    for ^2 { our @q = 5, $_ }
    method get { @q }
}
is-deeply LoopClass.get, [3], 'a loop body that declares the our';
is-deeply @LoopClass::q, [5, 1], '... which holds the last store';

# A routine of the nested scope means the our.
module NestedSub {
    my @q = 3;
    my $s = 3;
    { our @q = 5; our $s = 5; our sub inner { @q }; our sub inner-s { $s = 6; $s } }
    our sub outer { @q.push: 1; @q }
    our sub outer-s { $s }
}
is-deeply NestedSub::outer(), [3, 1], 'the outer sub has the my array';
is-deeply NestedSub::inner(), [5], 'the nested sub has the our array';
is NestedSub::inner-s(), 6, 'the nested sub stores to the our scalar';
is NestedSub::outer-s(), 3, 'the outer sub has the my scalar';

# An `our` that an outer `our` already declared stays one variable.
our @o = 3;
{ our @o; @o.push: 6 }
is-deeply @o, [3, 6], 'our in our is the same array';
if 1 { our @o = 7 }
is-deeply @o, [7], '... from a branch too';

# EVAL.
my $e = 3;
is EVAL('our $e = 5; $e'), 5, 'EVAL sees its own our';
is $e, 3, '... and leaves the my of the caller alone';
is $OUR::e, 5, '... while the package variable stays';
my @e = 3;
EVAL 'our @e = 5';
is-deeply @e, [3], 'the same for an array';
is-deeply @OUR::e, [5], '... and its package variable';
sub evaluates { my $v = 3; EVAL 'our $v = 5'; $v }
is evaluates(), 3, 'and in a routine';
