use v6;
use Test;

# An `our $x` in a block names the package's variable under a lexical short
# name: an enclosing `my $x` is another variable, untouched by it (#23620).

plan 34;

{
    my $a1 = 3;
    { our $a1 = 5; is $a1, 5, 'the block sees the package variable' }
    is $a1, 3, 'the enclosing my keeps its value after a block';
    is $OUR::a1, 5, 'the package variable outlives the block';
}
{
    my $a2 = 3;
    { our $a2 = 5 }
    $a2++;
    is $a2, 4, 'the enclosing my can be incremented afterwards';
    is $OUR::a2, 5, '... and the package variable is not';
}
{
    my $a3 = 3;
    if 1 { our $a3 = 5; $a3++ }
    is $a3, 3, 'an if branch';
    is $OUR::a3, 6, 'the package variable an if branch declared';
    given 7 { our $a3 = $_ }
    is $a3, 3, 'a given block';
    is $OUR::a3, 7, 'the package variable a given block assigned';
}
{
    my $a4 = 1;
    loop (my $i = 0; $i < 2; $i++) { our $a4 += 5 }
    is $a4, 1, 'a C-style loop';
    is $OUR::a4, 10, 'the package variable is one across iterations';
    for ^2 { our $a4 += 5 }
    is $a4, 1, 'a for loop';
    is $OUR::a4, 20, 'the for loop adds to the same package variable';
}
{
    my $a5 = 3;
    my &c = { $a5 };
    { our $a5 = 5; is c(), 3, 'a closure over the enclosing my, called in the block' }
    is c(), 3, '... and after it';
}
{
    my Int $a6 = 3;
    { our Str $a6 = "a"; is $a6, 'a', 'an our of another type' }
    is $a6, 3, 'the typed my keeps its value';
    $a6 = 4;
    is $a6, 4, 'the typed my keeps its type';
}
{
    my $a7 = 1;
    { is (our $a7 = 5) + 1, 6, 'our in an expression' }
    is $a7, 1, 'the my beside an our in an expression';
    is $OUR::a7, 5, 'the package variable declared in an expression';
}
{
    my $a8 = 1;
    { our ($a8, $b8) = 5, 6 }
    is $a8, 1, 'the my beside an our list';
    is $OUR::a8, 5, 'the package variable of an our list';
}

sub count { our $n1++; $n1 }
count;
is count(), 2, 'our $n++ keeps counting';
is $OUR::n1, 2, '... in the package variable';

sub count-if { if 1 { our $n2++; $n2 } }
count-if;
is count-if(), 2, 'our $n++ in a branch keeps counting';

my @list = (our $l1 = 3), (our $l2 = 4);
$l1++;
is-deeply @list, [3, 4], 'our declarations in a list';
is $OUR::l1, 4, 'the variable declared in a list is the package one';

{ our &code = sub { 7 } }
is &OUR::code(), 7, 'an our code variable is called through &OUR::';
is &GLOBAL::code(), 7, '... and through &GLOBAL::';

sub shadowed { 1 }
{ our &shadowed = sub { 7 } }
is &OUR::shadowed(), 7, '&OUR:: names the package variable, not the lexical sub';
is shadowed(), 1, 'the lexical sub is itself';

our $bound := 5;
is $bound, 5, 'our $x := VALUE at file scope';
my $source = 3;
our $alias := $source;
$alias = 4;
is $source, 4, 'our $x := $y aliases';
