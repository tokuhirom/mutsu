use v6;
use Test;

# An `our sub` that writes an outer variable while one of its inner blocks
# declares a variable of the same name (#26073).

plan 29;

module Plain {
    my $n = 1;
    our sub succ-it { my $r = do { my $n = 5; (1,).map({ try { $n } })[0] }; $n .= succ; "$r $n" }
    our sub incr    { { my $n = 5; $n++ }; $n++; $n }
    our sub assign  { { my $n = 5; my &c = { $n }; c() }; my $b = ($n = 7); "$b $n" }
    our sub get     { $n }
}
is Plain::succ-it(), '5 2', '.= writes the outer variable';
is Plain::succ-it(), '5 3', '... and the next call goes on from there';
is Plain::get(), 3, '... and another sub sees it';
is Plain::incr(), 4, '++ writes the outer variable';
is Plain::assign(), '7 7', 'an assignment as an expression';
is Plain::get(), 7, '... is seen by another sub';

module Blocked {
    {
        my $n = 1;
        our sub nested { my $r = do { my $n = 5; my &c = { { $n }() }; c() }; "$r$n" }
        our sub deeper { my $r = do { my $n = 5; my &c = { my &d = { $n + 1 }; d() }; c() }; $n++; "$r$n" }
        our sub mapped { my $r = do { my $n = 5; (1,).map({ try { $n } })[0] }; $n .= succ; "$r$n" }
    }
}
is Blocked::nested(), '51', 'a closure in a closure reads the inner variable';
is Blocked::deeper(), '62', 'so does a named one, beside a write of the outer';
is Blocked::mapped(), '53', 'and a try in a map block';
is Blocked::mapped(), '54', '... again';

{
    my $n = 1;
    our sub of-a-block { { my $n = 5; $n++ }; $n .= succ; $n }
}
is OUR::<&of-a-block>(), 2, 'an our sub of a block of the file';
is OUR::<&of-a-block>(), 3, '... keeps the value';

module AfterGrep {
    my $n = 1;
    our sub f { do { my $n = 5; (1,).grep({ try { $n } }).eager }; $n .= succ; $n }
    our sub g { do { my $n = 5; my @a = 1, 2; @a.map({ try { $n } }).eager }; $n .= succ; $n }
}
is AfterGrep::f(), 2, 'a write after a grep that reads the inner variable';
is AfterGrep::f(), 3, '... again';
is AfterGrep::g(), 4, 'after a map over an array';
is AfterGrep::g(), 5, '... again';

module Stepped {
    {
        my $n = 1;
        our sub mapped { my $r = do { my $n = 5; (1,).map({ $n++ })[0] }; $n++; "$r $n" }
        our sub sorted { my $r = do { my $n = 5; (3, 1).sort({ $_ + do { $n++ } }).join("-") }; "$r $n" }
        our sub first  { my $r = do { my $n = 5; (1, 2).first({ $n++ }); $n }; "$r $n" }
    }
}
is Stepped::mapped(), '5 2', 'a ++ in a map block steps the inner variable';
is Stepped::sorted(), '1-3 2', 'so does one in a sort block';
is Stepped::first(), '6 2', 'and one in a first block';

my $n = 1;
sub of-the-file { my $r = do { my $n = 5; (1,).map({ do { $n } })[0] }; $n++; "$r $n" }
sub assigning   { my $r = do { my $n = 5; (1, 2).grep({ ($n = 6) }).elems }; "$r $n" }
is of-the-file(), '5 2', "a do in a map block, beside a variable of the file";
is of-the-file(), '5 3', '... again';
is assigning(), '2 3', "an assignment in a grep block leaves the file's variable alone";

{
    my $n = 1;
    our sub through-a-closure { { my $n = 5; $n++ }; my &w = { $n .= succ }; w(); $n }
}
is OUR::<&through-a-closure>(), 2, 'a closure writes the outer variable';
is OUR::<&through-a-closure>(), 3, '... again';
is (do { my $n = 7; my &w = { $n .= succ }; w(); $n }), 8, 'and one of a block writes its own';

# What a closure holds is not what the sub it calls means by the name.
module Called {
    my $n = 100;
    our sub plain          { $n++; $n }
    our sub with-code(&c)  { (1, 2).map({ c($n); $n++ }).eager; $n }
}
{
    my $n = 1;
    my &caller = { my &held = { $n++ }; held(); Called::plain() };
    is caller(), 101, "a sub called from a closure that holds such a name";
    my &handing = { Called::with-code(-> $x { $n += $x }) };
    is handing(), 103, '... also one that calls a closure of the caller back';
    is $n, 205, "and the caller's variable has what its closures stored";
    my sub own { my $n = 7; my &f = { $n .= succ }; f(); $n }
    my &both = { my &held = { $n }; held(); own() };
    is both(), 8, 'a sub with a variable of its own';
}
