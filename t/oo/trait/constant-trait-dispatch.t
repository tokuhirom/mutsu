use Test;
plan 11;

my @seen;
multi trait_mod:<is>(Mu $v, :$track!, :$SYMBOL!) {
    @seen.push: ($SYMBOL, $v.^name, $track).join('/');
    99
}
constant Answer is track is track(42) = 3;
constant $scalar is track<word> = 4;
constant @items is track = 1, 2;
constant &callback is track = { 5 };
sub nested { my constant Local is track = 6; Local }
is @seen.join('|'), 'Answer/Int/True|Answer/Int/42|$scalar/Int/word|@items/List/True|&callback/Block/True|Local/Int/True',
    'handlers see the initializer, written symbol and argument at compile time';
is Answer, 3, 'the handler result does not replace the constant';
is $scalar, 4, 'scalar value';
is @items.join(','), '1,2', 'list value';
is callback(), 5, 'callable value';
is nested() + nested(), 12, 'a lexical constant in a sub';
is @seen.elems, 6, 'no repeated dispatch on sub entry';
throws-like 'constant Invalid is nosuch = 3', X::Multi::NoMatch,
    'no candidate for this constant trait';
throws-like 'my $v is nosuch = 3', X::Comp::Trait::Unknown,
    'the variable diagnostic is unchanged';
throws-like 'multi trait_mod:<is>(Mu $v, :$reject!, :$SYMBOL!) { die "refused" }; constant Bad is reject = 3',
    X::AdHoc, message => /refused/, 'an exception from the handler keeps its type';
throws-like 'constant Bad is track = die "initializer"', X::Comp::BeginTime,
    'the initializer itself still runs in a BEGIN region';
