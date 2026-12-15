use Test;

# A `handles` delegated method called on a closure's captured outer variable
# must not detach the variable from the closure: a later assignment is seen
# by every reader (CSS::Properties t/inherit.t: `$css.measure(:font-size)`
# delegated to `$!calc`, then `$css = CSS::Properties.new(...)` in a subtest).

plan 5;

class Calc {
    proto method measure(|c) {*}
    multi method measure(:font-size($_)!) { 15 }
}
class P {
    has $.v;
    has Calc $!calc handles <measure> = Calc.new;
}

my $css = P.new(v => 1);
my &f = {
    $css = P.new(v => 2);
    is $css.measure(:font-size), 15, "delegated call works";
    $css = P.new(v => 3);
    is $css.v, 3, "closure sees its own assignment after a delegated call";
};
f();
is $css.v, 3, "outer scope sees the closure's assignment";

subtest 'in a subtest block', {
    plan 2;
    $css = P.new(v => 4);
    $css.measure(:font-size);
    $css = P.new(v => 5);
    is $css.v, 5, "subtest sees the reassignment";
    is P.new(v => 6).measure(:font-size), 15, "delegation still answers";
}
is $css.v, 5, "outer scope sees the subtest's assignment";
