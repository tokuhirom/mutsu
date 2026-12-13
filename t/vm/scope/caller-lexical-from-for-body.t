use Test;

# A `for` body is a block whose caller is the scope running the loop, so
# `CALLER::LEXICAL::` written in it sees that scope's lexicals, though mutsu
# runs the body inline in the routine's frame (#21524).

plan 9;

{
    my @seen;
    sub a($v) { ++@seen[$v]; $v }
    my %cache;
    CALLER::LEXICAL::<&a>.wrap(-> $v {
        %cache{$v}:exists ?? %cache{$v} !! (%cache{$v} = callsame)
    }) for 1;
    a(1) for ^3;
    is-deeply @seen, [Any, 1], 'a statement-modifier for body wraps the block-scoped sub through CALLER::LEXICAL::';
}

{
    sub b { 1 }
    my $same;
    for 1 { $same = CALLER::LEXICAL::<&b> === &b }
    ok $same, 'a for block body sees the enclosing block\'s sub';
}

my $y = 9;
my $z = 7;
sub f {
    my $x = 2;
    my $y = 3;
    my @got;
    for 1 { @got.push: CALLER::LEXICAL::<$x> }
    @got.push: CALLER::LEXICAL::<$y> for 1;
    @got.push: CALLER::LEXICAL::<$y>;
    for 1 {
        for 2 {
            @got.push: CALLER::CALLER::LEXICAL::<$x>;
            @got.push: CALLER::CALLER::CALLER::LEXICAL::<$y>;
        }
    }
    for 1 {
        @got.push: CALLER::CALLER::LEXICAL::<$y>;
        @got.push: CALLER::CALLER::LEXICAL::<$z>;
    }
    @got
}
my @got = f();
is @got[0], 2, 'a for block body: CALLER::LEXICAL:: is the routine\'s scope';
is @got[1], 3, 'a statement-modifier for body: the same';
is @got[2], 9, 'outside any block: the routine\'s caller';
is @got[3], 2, 'two nested for bodies: CALLER::CALLER:: is the routine\'s scope';
is @got[4], 9, '... and one more level is the routine\'s caller';
is @got[5], 9, 'one for body: CALLER::CALLER:: is the routine\'s caller';
is @got[6], 7, '... which sees the caller\'s other lexicals';
