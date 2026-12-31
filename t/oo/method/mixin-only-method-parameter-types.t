use Test;

# A method of a role mixed into a value checks its arguments, also when its
# body only gives one of them back.

plan 14;

role R {
    method m(Int $x) { $x }
    method s(Str $x) { 5 }
    method p(Int $a, Str $b) { $b }
    multi method mm(Int $x) { $x }
    multi method mm(Str $x) { "s$x" }
    method !pv(Int $x) { $x }
    method cpv($y) { self!pv($y) }
}

my $v = 5 but R;
for 1..2 -> $round {
    throws-like { $v.m("a") }, X::TypeCheck::Binding::Parameter, "a wrong argument ($round)";
    is $v.m(3), 3, "a right one ($round)";
    dies-ok { $v.s(1) }, "a body that reads nothing ($round)";
    dies-ok { $v.p(1, 2) }, "a wrong second argument ($round)";
    is $v.p(1, "b"), "b", "two right ones ($round)";
    dies-ok { $v.cpv("a") }, "a private method ($round)";
}
is $v.mm("q"), "sq", 'a multi';
dies-ok { $v.mm(1.5) }, 'a multi without a candidate';
