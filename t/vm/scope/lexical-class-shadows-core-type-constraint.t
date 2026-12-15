use Test;

# A lexical class spelled like a core type (`my class Int`) is what a
# `my Int $x` in its scope is constrained to, not the core Int (#22286).
# The stores run inline (`try`), not in a `throws-like` closure, because
# the declaring block's own store path is the one under test.

plan 9;

{
    my class Int { has $.v }
    my Int $x = Int.new(v => 1);
    is $x.v, 1, 'the lexical class is accepted';
    try { $x = 5 };
    isa-ok $!, X::TypeCheck::Assignment,
        'a core Int is rejected by the lexical Int constraint';
    my Int $y;
    try { $y = 5 };
    isa-ok $!, X::TypeCheck::Assignment,
        'an uninitialized declaration checks against the lexical class too';
    my Int:D $d = Int.new(v => 2);
    try { $d = 7 };
    isa-ok $!, X::TypeCheck::Assignment,
        'a smiley on the shadowed spelling keeps the lexical class';
    my $c = { my Int $in; $in = 9; 'no die' };
    try { $c() };
    isa-ok $!, X::TypeCheck::Assignment, 'a closure in the scope sees the lexical class';
    my Int $u;
    is $u.^name, 'Int', 'the default is the lexical type object';
}

my Int $outside = 5;
is $outside, 5, 'outside the block, Int is the core type again';

sub r() {
    my class Str { }
    my Str $s;
    $s = 'x';
    'no die';
}
try { r() };
isa-ok $!, X::TypeCheck::Assignment, 'a routine-scoped lexical Str';

{
    my Int $core = 3;
    is $core, 3, 'a block with no lexical Int keeps the core constraint';
}
