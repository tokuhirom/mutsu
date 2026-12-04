use Test;

# `.subst` is answered by the `Str.subst` row alone (ADR-11276 §9.206): its
# fast path for a plain pattern and a literal replacement, and the
# interpreter's `dispatch_subst` for every other form, with the same `$/`.

plan 12;

is "hello world".subst(/o/, "0"), 'hell0 world', 'a regex and a literal';
is "hello world".subst(/o/, "0", :g), 'hell0 w0rld', ':g';
is "aaa".subst("a", "b", :global), 'bbb', 'a Str pattern with :global';
is "a.b".subst(".", "!"), 'a!b', 'a Str pattern is literal';

"abc".subst(/b/, "X");
is $/.from, 1, 'a single match sets $/';
"abc".subst(/z/, "X");
is-deeply $/, Nil, 'no match sets $/ to Nil';
"abcabc".subst(/b/, "Y", :g);
is $/.elems, 2, 'a global match sets $/ to the matches';

is "hello".subst(/l/, { .uc }, :g), 'heLLo', 'a closure replacement';
is "hello".subst(/l/, "L", :nth(2)), 'helLo', ':nth';
is 42.subst(/2/, "3"), '43', 'an Int invocant';
class S is Str {}
is S.new(value => "abc").subst(/b/, "B"), 'aBc', 'a Str subclass';
my $s = "x-y-z";
$s.subst("-", "+", :g);
is $s, 'x-y-z', 'the invocant is not changed';
