use Test;

# #20974: `subst-mutate` binds its invocant `is rw`, so a receiver that is an
# `is rw` accessor or a subscript element is written through its container.

plan 14;

class T {
    has $.s is rw = "abc";
    has $.ro = "abc";
    has Int $.n is rw = 5;
}

my $t = T.new;
is ~$t.s.subst-mutate("b", "x"), 'b', 'rw accessor: answers the Match';
is $t.s, 'axc', 'rw accessor: the attribute is substituted';
is-deeply $t.s.subst-mutate("zz", "q"), Nil, 'rw accessor: a miss answers Nil';
is $t.s, 'axc', 'rw accessor: a miss leaves the attribute';

throws-like { $t.ro.subst-mutate("b", "x") }, X::Multi::NoMatch,
    'a read-only accessor binds no candidate';
is $t.ro, 'abc', 'the read-only attribute is untouched';

throws-like { $t.n.subst-mutate("5", "6") }, X::TypeCheck::Assignment,
    'the store obeys the attribute type';
is $t.n, 5, 'a refused store leaves the typed attribute';

my %h = a => "abc";
is ~%h<a>.subst-mutate("b", "x"), 'b', 'hash element: answers the Match';
is %h<a>, 'axc', 'hash element: substituted in place';

my @a = "abc", "def";
@a[1].subst-mutate(/e/, "E");
is-deeply @a, ["abc", "dEf"], 'array element: substituted in place';
@a[0].subst-mutate("a", "A", :g);
is @a[0], 'Abc', 'array element: adverbs pass through';

my @b = 1, 2;
@b[0].subst-mutate("1", "9");
is-deeply @b, ["9", 2], 'a Cool element takes the substituted Str';

throws-like { "abc".subst-mutate("b", "x") }, X::Multi::NoMatch,
    'a literal receiver still binds no candidate';
