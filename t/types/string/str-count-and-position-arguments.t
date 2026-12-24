use Test;

# #23511: the counts and positions Str methods take are coerced with .Int.

plan 46;

is "abc".chop(1.9), "ab", 'chop(1.9)';
is "abc".chop("1.5"), "ab", 'chop("1.5")';
is "abc".chop(10 ** 30), "", 'chop of more than there is';
is "abc".chop(-1), "abc", 'chop of a negative count';
is "abc".chop(1e30), "", 'chop(1e30)';
throws-like { "abc".chop("x") }, X::Str::Numeric, 'chop("x")';
throws-like { "abc".chop(Inf) }, X::Numeric::CannotConvert, 'chop(Inf)';

is "a".indent(2.7), "  a", 'indent(2.7)';
is "a".indent("2.7"), "  a", 'indent("2.7")';
is "    a".indent(-2.7), "  a", 'indent(-2.7)';
is "a".indent(<1>), " a", 'indent of an allomorph';
throws-like { "a".indent("x") }, X::Str::Numeric, 'indent("x")';
is "\tquack".indent(12), "\t\t    quack", 'tabs are continued with tabs';
is "\tquack".indent(9), "\t\t quack", '... and spaces for the rest';
is "\tquack".indent(4), "\t    quack", '... only spaces below a tab stop';
is " \tq".indent(8), " \t        q", 'mixed white space gets spaces';
is "\x[2003]q".indent(2), "\x[2003]\x[2003]\x[2003]q", 'other white space is repeated';
is "\t\nx".indent(8), "\t        \n        x", 'a line of white space gets spaces';
is "\n\t".indent(8), "\n\t\t", '... unless it is the end of the string';

nok "bécé".contains("b", 10), 'contains past the end';
nok "abc".contains("", 4), 'contains of nothing past the end';
ok "abc".contains("", 3), 'contains of nothing at the end';
nok "abc".contains(/b/, 10), 'contains of a regex past the end';
ok "abc".contains("c", "2"), 'contains from a string position';
nok "abc".contains("a", True), 'contains from a Bool position';
nok "abc".contains("b", 5/2), 'contains from a fraction';
throws-like { "abc".contains("a", "x") }, X::Str::Numeric, 'contains("a", "x")';
throws-like { "abc".contains("a", *-1) }, X::Multi::NoMatch, 'contains counts from no end';
ok "abc".substr-eq("c", *-1), 'substr-eq does';
ok "abc".substr-eq("c", 2.5), 'substr-eq from a fraction';

for (contains => -1, contains => 1e34, substr-eq => -1, substr-eq => 1e34,
     index => -1, rindex => 1e34, indices => -1) -> (:key($method), :value($pos)) {
    my $failure = "abc"."$method"("a", $pos);
    subtest "$method from $pos" => {
        plan 3;
        isa-ok $failure, Failure;
        is $failure.exception.what, "Position in calling '$method'", 'what';
        is $failure.exception.got, $pos.Int, 'got';
        $failure.so;
    }
}

is-deeply "2x7 2.7".comb(2.7).List, ("2.7",), 'comb of a fraction looks for it';
is-deeply "a b ab".comb(<a b>).List, ("a b",), 'comb of a list looks for its string';
is-deeply "abc".comb(True).List, <a b c>, 'comb(True)';
for { $_ }, *, Any, sub ($x) { $x } -> $matcher {
    throws-like { "abc".comb($matcher) }, X::Multi::NoMatch, "comb($matcher.^name())";
}
is "abc".substr, "abc", 'substr of the whole string';
is substr("abc"), "abc", 'substr("abc")';
