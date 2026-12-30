use Test;

# `OP=` and `.=` assign to what the subscript answers. An element that is bound
# to an Array or a Hash is that container, so the assignment is a list
# assignment to it.

plan 6;

subtest 'an element of an Array or a Hash' => {
    my @v = 1, 2;
    my @l;
    @l[2] := @v;
    @l[2] .= reverse;
    is-deeply @v, [2, 1], '.=';
    @l[2] += 2;
    is-deeply @v, [4], '+=';
    my %h;
    %h<a> := @v;
    %h<a> .= map(* + 1);
    is-deeply @v, [5], '.= with an argument';
    %h<a> &&= 7;
    is-deeply @v, [7], '&&=';
    %h<a> //= 8;
    is-deeply @v, [7], '//= leaves a defined one alone';
    ok %h<a> =:= @v, 'the binding stays';
    dies-ok { %h<a>++ }, '++ is refused';
    dies-ok { %h<a> = 1 }, 'and so is =';
    is-deeply @v, [7], 'which write nothing';
}

subtest 'a bound Hash' => {
    my %v = a => 1;
    my %h;
    %h<x> := %v;
    %h<x> .= map({ .key => 5 });
    is-deeply %v, %(a => 5), '.=';
    %h<x> ,= (b => 2);
    is-deeply %v, %(a => 5, b => 2), ',= adds a pair';
}

subtest 'an item of a List' => {
    my @v = 1, 2;
    my $l = (@v, 3);
    $l[0] .= reverse;
    is-deeply @v, [2, 1], '.=';
    $l[0] += 5;
    is-deeply @v, [7], '+=';
    throws-like { $l[1] += 1 }, X::Assignment::RO, 'a bare value is refused';
}

subtest 'another name of the element' => {
    my @v = 1, 2;
    my @l;
    @l[2] := @v;
    my \q = @l[2];
    q = 7, 9;
    is-deeply @v, [7, 9], 'a sigilless name';
    sub t(\p) { p = 5, 6 }
    t(@l[2]);
    is-deeply @v, [5, 6], 'a sigilless parameter';
}

subtest 'a sigilless name of an element that does not exist' => {
    my %h;
    my \s = %h<z>;
    { temp s = 7; is %h<z>, 7, 'temp writes it' }
    nok %h<z>.defined, 'and restores it';
    given s { $_ = 8 }
    is %h<z>, 8, 'given writes it';
}

subtest 'the value of a Pair' => {
    my $p = Pair.new('a', my $v = 1);
    $p.value[0] = 7;
    is $v, 7, 'is the one element of itself';
    my %h = a => 1;
    .value[0] = 7 for %h;
    is-deeply %h, %(a => 7), 'in a loop over a Hash';
    my $q = a => 1;
    throws-like { $q.value[0] = 7 }, X::Assignment::RO, 'a bare value is refused';
    throws-like { $p.value[1] = 7 }, X::OutOfRange, 'and so is another position';
}
