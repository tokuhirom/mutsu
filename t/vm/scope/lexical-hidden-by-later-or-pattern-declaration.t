use Test;

# A `++` or `--` of an attribute stores like an assignment; a constant, a
# `state` variable or a pattern's term is another variable than the enclosing
# one of its name.

plan 45;

# --- steps of attributes ------------------------------------------------------

subset Small of Int where * < 5;

class Clause {
    has Int $.x where * < 5;
    has UInt $.u = 0;
    has Small $.s = 4;
    has Str $.t;
    has Int $.w is rw where * < 5 = 4;
    method post       { $!x++; $!x }
    method pre        { ++$!x; $!x }
    method closure    { my &f = { $!x++ }; f; $!x }
    method tried      { try $!x++; $!x }
    method many       { $!x++ for ^3; $!x }
    method down       { $!u--; $!u }
    method small      { $!s++; $!s }
    method text       { $!t++; $!t }
    method accessor   { $.w++; $!w }
}

for <post pre closure small down text accessor> -> $m {
    throws-like { Clause.new(x => 4)."$m"() }, X::TypeCheck::Assignment, "$m step is checked";
}
is Clause.new(x => 3).post, 4, 'an accepted step is stored';
is Clause.new(x => 4).tried, 4, 'a refused step changes nothing';
is Clause.new(x => 1).many, 4, 'steps in a loop are accepted';
throws-like { Clause.new(x => 3).many }, X::TypeCheck::Assignment, '... until the clause refuses one';
{
    my $a = Clause.new(x => 0);
    my $refused = 0;
    for ^60 { try { $a.post; 1 } // $refused++ }
    is ($a.x, $refused), (4, 56), 'a hot method goes on checking';
}
role Counts { has Int $.n where * < 3 = 2; method step { $!n++ } }
class Counter does Counts { }
throws-like { Counter.new.step }, X::TypeCheck::Assignment, 'the clause of a role attribute';

# --- terms of a pattern -------------------------------------------------------

{
    my $p = 5;
    "ab" ~~ /:my \nn = $p; a { nn++ }/;
    is $p, 6, 'a step of a pattern\'s term reaches its variable';
    "ab" ~~ /:my \mm := $p; a { ++mm; mm--; mm-- }/;
    is $p, 5, '... in every form';
    my $seen;
    "ab" ~~ /:my \kk = $p; a { for 1..2 { kk++ }; $seen = kk }/;
    is ($p, $seen), (7, 7), '... from a nested block';
    sub f { "ab" ~~ /:my \nn = $p; a { nn++ }/ }
    f;
    is $p, 8, '... and in a sub';
}

# --- state variables in a closure ---------------------------------------------

{
    my $e = 7;
    my &c;
    for 1 { if 1 { state $e = 3; &c = { $e++ } } }
    c; c;
    is (c(), $e), (5, 7), 'a state variable of a branch in a loop';
    my @c;
    for 1..3 { if 1 { state $e = 3; @c.push: { $e++ } } }
    is (@c[0](), @c[1](), @c[2](), $e), (3, 3, 3, 7), '... one for each pass';
}
my $outer = 7;
my &kept;
sub keeps { if 1 { state $outer = 3; &kept = { $outer++ } }; $outer }
is keeps(), 7, 'the sub reads the enclosing variable';
kept; kept;
is (kept(), $outer), (5, 7), 'the closure has the state variable of the sub';

# --- constants ----------------------------------------------------------------

my $e = 7;
{
    my @seen;
    sub in-loop   { "ab" ~~ /a { for 1 { constant $e = 3; @seen.push: $e }; @seen.push: $e }/ }
    sub in-branch { "ab" ~~ /a { if 1 { constant $e = 3; @seen.push: $e } }/; @seen.push: $e }
    sub on-top    { "ab" ~~ /a { constant $e = 3; @seen.push: $e }/; @seen.push: $e }
    in-loop;
    is (@seen.splice, $e), ((3, 7), 7), 'a constant in a loop of a pattern\'s code';
    in-branch;
    is (@seen.splice, $e), ((3, 7), 7), '... in a branch';
    on-top;
    is (@seen.splice, $e), ((3, 7), 7), '... in the block itself';
}
{
    my $q = 90;
    { my $f = { $q }; constant $q = 5; is $f(), 5, 'a closure ahead of the constant means the constant' }
    is $q, 90, '... and the enclosing variable stays';
    { my $f = { $q }; constant $q = 2 + 3; is $f(), 5, '... of an expression' }
    { my $f = { "a$q" }; constant $q = <a b>; is $f(), 'aa b', '... of a list' }
    my @seen;
    for 1..2 { my $f = { $q }; constant $q = 6; @seen.push: $f() }
    for 1..2 { my $f = { $q }; constant $q = 8; @seen.push: $f() }
    is @seen, (6, 6, 8, 8), '... in loops';
    is $q, 90, '... which leave the enclosing variable';
}
{
    my @a = 7;
    my %h = a => 7;
    my $add = { @a.push: 1; %h<b> = 1 };
    if 1 { constant @a = 3, 4; constant %h = b => 4; is (@a, %h<b>), ((3, 4), 4), 'constants with a sigil' }
    is @a, (7,), 'the enclosing array keeps its elements';
    is %h<a>, 7, '... and so does the hash';
    $add();
    is @a, (7, 1), 'the closure and the block share the array';
    is %h<b>, 1, '... and the hash';
    { my $f = { @a[1] }; constant @a = 5, 6; is $f(), 6, 'an array constant after the closure' }
    is @a, (7, 1), '... leaves the array alone';
}
{
    my $q = 90;
    my $f = { $q };
    { (constant $q = 5); is $q, 5, 'a constant in parentheses' }
    is ($q, $f()), (90, 90), '... does not change the enclosing variable';
    if 1 { my $r = constant $q = 5; is ($q, $r), (5, 5), 'a constant as a value' }
    is $q, 90, '... does not either';
}
{
    my $q = 90;
    my @q = 90;
    my $f = { $q };
    { constant $q = 5; is $q, 5, 'the first of two blocks with a constant' }
    { constant $q = 6; is $q, 6, '... and the second' }
    is ($q, $f()), (90, 90), '... leave the enclosing variable';
    { constant @q = 5, 6 }
    { constant @q = 6, 7 }
    is @q, (90,), '... and the enclosing array';
}
