use Test;

# A multi method whose candidates differ by an integer comparison (`UInt`, a
# subset of one comparison, an `Int` literal) caches its winner under the
# comparisons' outcomes. Every call must still reach the candidate the full
# dispatch picks.

plan 25;

subset Small of Int where * < 100;
enum E (Lo => -1, Hi => 1);

class M {
    multi method u(UInt:D $n) { "uint $n" }
    multi method u(Int:D $n)  { "int $n" }
    multi method u(Str:D $s)  { "str $s" }
    multi method u(Int:U $)   { 'type' }

    multi method s(Small $n, Int $m)   { "small $n" }
    multi method s(Int $n, UInt $m)    { "big $n" }
    multi method s(Cool $n, $m)        { "cool $n" }

    multi method fact(0)      { 1 }
    multi method fact(Int $n) { $n * self.fact($n - 1) }

    multi method d(UInt $n)   { "uint+" ~ callsame }
    multi method d(Int $n)    { "int+" ~ nextsame }
    multi method d(Any $n)    { "any" }

    multi method o(UInt $n, UInt $k = 7) { "o $n $k" }
    multi method o(Int $n, *%h)          { "oh $n" }

    multi method n(UInt $n, :$k) { "k {$k // '-'} $n" }
    multi method n(Int $n, :$k)  { "neg {$k // '-'} $n" }

    multi method only-u(UInt $n) { $n }
}
my $m = M.new;

is (^6).map({ $m.u($_ - 3) }).join(','), 'int -3,int -2,int -1,uint 0,uint 1,uint 2', 'UInt beside Int at one site';
is (1, 'a', -1, Int, 2).map({ $m.u($_) }).join(','), 'uint 1,str a,int -1,type,uint 2', 'type changes at one site';
is (5, 10**30, -10**30, 6).map({ $m.u($_) }).join(','), "uint 5,uint {10**30},int {-10**30},uint 6", 'big integers';
is (Hi, Lo, 3).map({ $m.u($_) }).join(','), 'uint Hi,int Lo,uint 3', 'enum values';
is (True, 4).map({ $m.u($_) }).join(','), 'uint True,uint 4', 'a Bool';
is (<5>, 5, <-5>).map({ (try $m.s($_, 1)) // 'none' }).join(','), 'small 5,small 5,small -5', 'allomorphs';

is (1, 200, 3).map({ $m.s($_, 1) }).join(','), 'small 1,big 200,small 3', 'a user subset';
is $m.s(200, -1), 'cool 200', 'two comparisons, both failing';
is $m.s(2, -1), 'small 2', 'two comparisons, one failing';
is $m.s('x', 1), 'cool x', 'an argument no comparison applies to';
is $m.s(2.5, 1), 'cool 2.5', 'a Rat';

is $m.fact(10), 3628800, 'a literal ends the recursion';
is $m.fact(5), 120, 'and again';

is (1, -1, 1).map({ $m.d($_) }).join(','), 'uint+any,any,uint+any', 'redispatch on every turn';
is $m.d(-1), 'any', 'nextsame past the subset candidate';
is $m.d(1), 'uint+any', 'callsame from the subset candidate';

is $m.o(1), 'o 1 7', 'an omitted subset parameter';
is $m.o(1, 2), 'o 1 2', 'a passed one';
is $m.o(-1), 'oh -1', 'the comparison fails';
throws-like { $m.o(1, -2) }, X::Multi::NoMatch, 'the second one fails';

is (1, -1).map({ $m.n($_, k => 5) }).join(','), 'k 5 1,neg 5 -1', 'a named argument after';
is (1, -1).map({ $m.n(:k(6), $_) }).join(','), 'k 6 1,neg 6 -1', 'a named argument before';

is (M.u(1), M.u(-1)).join(','), 'uint 1,int -1', 'on the type object';

my @r = (1, -1, 2, -2).map: { try { $m.only-u($_) } // 'no' };
is @r.join(','), '1,no,2,no', 'no candidate for a failed comparison';

class P is M {
    multi method u(Small:D $n) { "sub $n" }
}
is (5, 500).map({ P.new.u($_) }).join(','), 'sub 5,uint 500', 'a subclass adds a candidate';
