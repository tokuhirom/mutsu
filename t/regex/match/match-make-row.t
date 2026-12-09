use Test;

# `Match.make` is answered by the `Match.make` row at every call site,
# including a Match held in a variable or array element (a `CallMethodMut`
# site), with no VM-side intercept (ADR-11276 §9.258).

plan 8;

grammar G { token TOP { <num> }; token num { \d+ } }
class A {
    method TOP($/) { make $<num>.made * 2 }
    method num($/) { $/.make(+$/) }
}
is G.parse("21", :actions(A)).made, 42, 'make in actions, sub and method forms';

"abc" ~~ /b/;
my $m = $/;
is $m.make(42), 42, '.make on a variable returns the value';
is $m.made, 42, '.made reads it back';
is $/.made, 42, 'the same Match seen through $/ sees it';

my @ms = ("xy" ~~ /x/);
@ms[0].make("e");
is @ms[0].made, "e", '.make on an array element writes in place';

class M is Match {}
my $sub = M.new(:orig("q"), :from(0), :pos(1));
$sub.make(7);
is $sub.made, 7, '.make on a Match subclass instance';

my $mm = "z" ~~ /z/;
my $meth = "make";
is $mm."$meth"(9), 9, 'dynamic method name';
is $mm.made, 9, 'dynamic make is seen by .made';
