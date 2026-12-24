use Test;

# A `.subst` replacement is called with the match whenever its `.count` is not
# zero, whatever kind of callable it is.

plan 13;

sub joined($a, $b) { "$a-$b" }
sub one($a)        { "($a)" }
sub named($a, :$k) { "($a$k)" }
sub none()         { "z" }

is "abc".subst(/b/, &uc.assuming()), "aBc", '&uc.assuming()';
is &uc.assuming().count, 1, '.count of a built-in with nothing assumed';
is &uc.assuming("x").count, 0, '.count of a built-in with its argument assumed';
is "abc".subst(/b/, &joined.assuming("x")), "ax-bc", 'one of two arguments assumed';
is "abc".subst(/b/, &one.assuming("x")), "a(x)c", 'the only argument assumed';
is "abcb".subst(/b/, &named.assuming(:k<z>), :g), "a(bz)c(bz)", 'a named argument assumed';
is "abc".subst(/b/, &none), "azc", 'a declared sub without parameters';

my &mixed = { .uc } but role { method extra { 1 } };
is "abc".subst(/b/, &mixed), "aBc", 'a block with a role mixed in';
my &mixed-match = { "<$/>" } but role { method extra { 1 } };
is "abc".subst(/b/, &mixed-match), "a<b>c", 'and it sees $/';

is "abc".subst(/bc/, &uc o &flip), "aCB", 'a composition';
is "abc".subst(/bc/, { "<$_>" } o *.uc), "a<BC>", 'a composition ending in a block';
is "abc".subst(/b/, "x" but role { method extra { 1 } }), "axc",
    'a string with a role mixed in is still a string';

my $s = "abcb";
$s.subst-mutate(/b/, &uc o &flip, :g);
is $s, "aBcB", '.subst-mutate with a composition';
