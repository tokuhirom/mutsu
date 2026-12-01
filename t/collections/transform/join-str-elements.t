use Test;

# `.join` over a list whose elements are all plain `Str` takes the in-place
# join (no per-element probe or copy); these pin that it still answers what
# the general path does, and that a non-`Str` element still reaches the
# general path's checks.

plan 12;

is "the quick brown fox".split(" ").join("-"), "the-quick-brown-fox", 'split then join';

my @parts = "a b c".split(" ");
is @parts.join(","), "a,b,c", 'array of Str';
is @parts.join, "abc", 'default separator';
is ().join("-"), "", 'empty list';
is ("x",).join("-"), "x", 'one element';

# A combining mark at a seam composes, as on the general path (#17889).
is ("a", "\x[301]").join, "\x[e1]", 'NFC across the seam';
is ("e", "\x[301]").join("").chars, 1, 'one grapheme after the join';

# Mixed elements still go through the general path.
is ("a", 1, 2.5).join("|"), "a|1|2.5", 'Str with numbers';

# An allomorph is not a plain Str: it joins as its string part.
is ("a", <42>).join("-"), "a-42", 'allomorph element';

# A zero-denominator Rational still dies like its own .Str (GH #9621).
dies-ok { ("a", 1/0).join(",") }, 'zero denominator among Str elements dies';

# An array with a hole and a default reads the default.
my @d is default("D") = "a", "b";
@d[3] = "z";
is @d.join(","), "a,b,D,z", 'hole reads the default';

# An undefined element warns and joins as the empty string.
my $w = 0;
{
    CONTROL { when CX::Warn { $w++; .resume } }
    is ("a", Str, "b").join("-"), "a--b", 'type object joins as empty';
}
