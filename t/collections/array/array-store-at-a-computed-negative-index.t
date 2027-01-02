use Test;

plan 3;

# A subscript computed to be below 0 names no element: nothing is stored, and no
# hash or array element is made in its place.
subtest 'a store at a computed negative index dies' => {
    my $i = -1;
    my $scalar;
    throws-like { $scalar[$i] = 5 }, X::OutOfRange, 'an undefined scalar', got => -1;
    nok $scalar.defined, '... stays undefined';
    my $fraction;
    my $below = -1.5;
    throws-like { $fraction[$below] = 5 }, X::OutOfRange, 'a fraction', got => -1;
    my $text = "-1";
    my $by-string;
    throws-like { $by-string[$text] = 5 }, X::OutOfRange, 'a string', got => -1;
    my %h;
    throws-like { %h<a>[$i] = 9 }, X::OutOfRange, 'an element of a hash that is not there', got => -1;
    my %filled = a => [1, 2];
    throws-like { %filled<a>[$i] = 9 }, X::OutOfRange, 'an array in a hash', got => -1;
    is-deeply %filled<a>, [1, 2], '... stays as it was';
    my @rows;
    throws-like { @rows[0][$i] = 9 }, X::OutOfRange, 'a row', got => -1;
    my $deep;
    throws-like { $deep[$i][0] = 9 }, X::OutOfRange, 'the first of two subscripts', got => -1;
    throws-like { $deep[$i]<b> = 9 }, X::OutOfRange, 'before a key', got => -1;
    throws-like { %h<x><y>[$i] = 9 }, X::OutOfRange, 'the last of three subscripts', got => -1;
    my class C { has $.a; method m($i) { $!a[$i] = 5 } }
    throws-like { C.new.m(-1) }, X::OutOfRange, 'an attribute', got => -1;
    my %keys;
    %keys{$i} = 1;
    %keys<a>{$i} = 2;
    is %keys{"-1"}, 1, 'a hash has such a key';
    is %keys<a>{"-1"}, 2, '... and so has one below it';
}

subtest 'temp and let at a computed negative index' => {
    my $i = -1;
    my $a;
    try { temp $a[$i] = 5 };
    isa-ok $!, X::OutOfRange, 'temp';
    try { let $a[{ $_ - 1 }] = 5; Nil };
    isa-ok $!, X::OutOfRange, 'let, with a block';
    nok $a.defined, 'the variable stays undefined';
}

subtest 'a sub without a signature as the subscript of a store' => {
    my @a = 1, 2, 3;
    @a[sub { 1 }] += 4;
    is-deeply @a, [1, 6, 3], 'a sub that takes nothing';
    @a[sub () { 1 }] += 4;
    is-deeply @a, [1, 10, 3], 'with an empty signature';
    @a[sub { @_[0] - 1 }] += 4;
    is-deeply @a, [1, 10, 7], 'one that reads @_ gets the length';
    my $u = [];
    $u[sub { 1 }] ||= 7;
    is $u[1], 7, '||=';
    { temp @a[sub { 0 }] = 9; is @a[0], 9, 'temp' }
    is @a[0], 1, '... is restored';
    undefine @a[sub { 2 }];
    nok @a[2].defined, 'undefine';
    my @s = 1, 2;
    @s[sub { 1 }] .= succ;
    is-deeply @s, [1, 3], '.= succ';
}
