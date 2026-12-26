use Test;

# A variable that a regex declares (`:my $x`) belongs to the block the regex is
# written in, and keeps what the last match gave it.

plan 41;

my $x = 'outer';
my @x = 'outer';

sub direct() { "ab" ~~ / a :my $x = 1; b /; $x }
is direct(), 1, 'a match declares in the sub around it';
is $x, 'outer', '... and leaves the outer variable alone';

is (sub { "abab" ~~ m:g/ a :my $x = 1; b /; $x })(), 1, 'm:g//';
is (sub { "abab" ~~ m:2nd/ a :my $x = 1; b /; $x })(), 1, 'm:2nd//';
is (sub { "abab" ~~ m:ov/ a :my $x = 1; b /; $x })(), 1, 'm:ov//';
is (sub { "abab" ~~ m:ex/ a :my $x = 1; b /; $x })(), 1, 'm:ex//';
is (sub { "abab" ~~ m:p(2)/ a :my $x = 1; b /; $x })(), 1, 'm:p(2)//';
is (sub { "abab" ~~ m:g/ a :my $y = 1; { $y = $/.from } b /; $y })(), 2, 'the last match of m:g// counts';
is (sub { "abab".match(/ a :my $x = 1; b /, :g); $x })(), 1, '.match(:g)';
is (sub { "abab".comb(/ a :my $x = 1; b /); $x })(), 1, '.comb';
is (sub { "abab".split(/ a :my $x = 1; b /); $x })(), 1, '.split';
is (sub { "abab".subst(/ a :my $x = 1; b /, "c"); $x })(), 1, '.subst';
is (sub { "abab".contains(/ a :my $x = 1; b /); $x })(), 1, '.contains';
is (sub { <ab b>.grep(/ a :my $x = 1; b /); $x })(), 1, '.grep';
is (sub { <ab b>.first(/ a :my $x = 1; b /); $x })(), 1, '.first';
is (sub { given "ab" { when / a :my $x = 1; b / { $x } } })(), 1, 'when';
is (sub { $_ = "abab"; s/ a :my $x = 1; b /c/; $x })(), 1, 's///';
is (sub { $_ = "abab"; s:2nd/ a :my $x = 1; b /c/; "$x $_" })(), '1 abc', 's:2nd///';
is (sub { $_ = "abab"; my $r = S/ a :my $x = 1; b /{$x}/; "$x $r" })(), '1 1ab', 'S///';
is (sub { $_ = "abab"; s[ a :my $x = 1; b ] = "q"; "$x $_" })(), '1 qab', 's[] = ...';
is $x, 'outer', 'none of them touched the outer variable';

sub matches($regex) { "ab" ~~ $regex }
is (sub { matches(rx/ a :my $x = 1; b /); $x })(), 1, 'a regex matched in another sub';
is (sub { my $r = rx/ a :my $x = 1; b /; matches($r); $x })(), 1, '... held in a variable';
is-deeply (sub { matches(rx/ a :my @x = 1, 2; b /); @x })(), [1, 2], '... with an array';
is-deeply (sub { "ab".comb(/ a :my @x = 1, 2; b /); @x })(), [1, 2], 'an array after .comb';
is-deeply @x, ['outer'], 'the outer array is left alone';
is-deeply (sub { "ab".contains(/ a :my %h = a => 1; b /); %h })(), %(a => 1), 'a hash after .contains';
is (sub { "ab".contains(/ a :my $a-b = 1; b /); $a-b })(), 1, 'a name with a hyphen';

is (sub { "ab" ~~ / a :my $x = 1; b /; my $c = { $x++ }; $c(); $x })(), 2, 'a closure shares the variable';
is (sub { my @c; for ^3 -> $i { "ab" ~~ / a :my $x = $i; b /; @c.push({ $x }) }; @c.map({ $_() }).join })(),
    '012', 'each round of a loop has its own';
is (sub { "ab" ~~ / a :my ($x, $y) = 1, 2; b /; "$x $y" })(), '1 2', 'a list of variables';
is (sub { "ab" ~~ / a :our $z = 4; b /; $z })(), 4, ':our';

sub deep($n) { "ab" ~~ / a :my $x = $n; b /; ($n ?? deep($n - 1) !! '') ~ $x }
is deep(3), '0123', 'each call has its own';

class A { method m { "ab" ~~ / a :my $x = 1; b /; $x } }
is A.m, 1, 'in a method';

is-deeply (sub { "ab" ~~ / a :my $x; b /; $x })(), Any, 'without a value';
is-deeply (sub { "ab" ~~ / a :my Int $x; b /; $x })(), Int, '... with a type';
is-deeply (sub { my $in; "ab" ~~ / a :my Int $x; { $in = $x } b /; $in })(), Int, '... inside the regex';
is-deeply (sub { "ab" ~~ / a :my int $x; b /; $x })(), 0, '... with a native type';
is-deeply (sub { "cd" ~~ / a :my $x = 1; b /; $x })(), Any, 'when the clause was not reached';
dies-ok { "ab" ~~ / a :my Int $x = 1; b /; $x = "s" }, 'the type is kept';

is (sub { EVAL q["ab" ~~ / a :my $x = 1; b /; $x] })(), 1, 'in EVAL';
