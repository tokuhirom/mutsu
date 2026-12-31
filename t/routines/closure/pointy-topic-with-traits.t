use Test;

# A `$_` parameter with a trait, a type or a `where` clause is the block's own:
# the enclosing `$_` reads the same after the block. So is that of a loop.

plan 34;

$_ = 5;
given 3 -> $_ is copy { $_++; is $_, 4, 'is copy is writable' }
is $_, 5, 'given -> $_ is copy';
given 3 -> Int $_ is copy { $_++ }
is $_, 5, 'given -> Int $_ is copy';
given 3 -> int $_ is copy { $_++ }
is $_, 5, 'given -> int $_ is copy';
given 3 -> $_ where 3 { is $_, 3, 'the parameter with a where clause' }
is $_, 5, 'given -> $_ where';
{
    my $a = 1;
    given $a <-> $_ { $_++ }
    is $_, 5, 'given <-> $_';
    is $a, 2, 'which writes the source';
    given $a -> $_ is raw { $_++ }
    is $_, 5, 'given -> $_ is raw';
    is $a, 3, 'which writes the source too';
    given $a <-> $_ { given $_ <-> $_ { $_++ }; $_++ }
    is $_, 5, 'nested blocks';
    is $a, 5, 'which write the source';
}
with 3 -> $_ is copy { $_++ }
is $_, 5, 'with -> $_ is copy';
if 3 -> $_ is copy { $_++ }
is $_, 5, 'if -> $_ is copy';
$_ = 6;
is $_, 6, 'the enclosing $_ is assigned after such blocks';

for 1, 2 { given 3 -> $_ is copy { $_++ }; is $_, ++$, 'in a loop' }
{
    sub f { $_ = 8; given 3 -> $_ is copy { $_++ }; $_ }
    is f(), 8, 'in a routine';
}
{
    my &c;
    given 3 -> $_ is copy { &c = -> { $_++ } }
    c();
    is c(), 4, 'a closure keeps the parameter';
    is $_, 6, 'and leaves the enclosing $_ alone';
}
{
    my $*d = 1;
    given $*d <-> $_ { $_ = 5 }
    is $*d, 5, 'a dynamic variable is written';
}

{
    my $n = 0;
    my @seen;
    while ++$n < 3 && $n -> $_ { @seen.push({ $_ }) }
    is-deeply @seen.map({ $_() }).List, (1, 2), 'while -> $_: each pass has its own';
    is $_, 6, 'and the enclosing $_ is back';
}
{
    my $n = 0;
    until $n++ -> $_ { is $_, 0, 'until -> $_' }
    is $_, 6, 'after until';
    $n = 0;
    while $n++ < 2 -> Bool $_ { }
    is $_, 6, 'after while -> Bool $_';
    $n = 0;
    while $n++ < 2 -> $_ is copy { $_ = 1 }
    is $_, 6, 'after while -> $_ is copy';
    my $a = 2;
    while $a <-> $_ { $_-- }
    is $a, 0, 'while <-> $_ writes the condition';
    is $_, 6, 'after while <-> $_';
}
{
    my $n = 0;
    my @seen;
    repeat while $n++ < 2 -> $_ { @seen.push: .raku }
    is @seen, <Mu Bool::True Bool::True>, 'repeat while -> $_';
    is $_, 6, 'after repeat while';
}
{
    my $n = 0;
    L: while $n++ < 3 -> $_ { for 1, 2 { next L if $n == 2 } }
    is $_, 6, 'a loop left early';
}
{
    $_ = "a-b";
    given "c" -> $_ is copy { $_ .= uc; is $_, 'C', '.= on the copy' }
    s/b/q/;
    is $_, 'a-q', 's/// after the block';
}
