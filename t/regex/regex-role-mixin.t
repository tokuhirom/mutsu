use Test;

# A role mixed into a named regex stays with its declaration, and a regex with
# roles still matches as the regex it is (#24029).

plan 36;

role Tagged { has $.tag is rw = "none"; method hello { "hello from " ~ self.name } }
role Plain { }

{
    my regex r { a }
    &r does Tagged;
    is &r.hello, "hello from r", "a method of the role answers on a later reference";
    ok &r ~~ Tagged, "the regex does the role";
    ok &r ~~ Regex, "and is still a Regex";
    is &r.^name, "Regex+\{Tagged}", "the type name names both";
    &r.tag = "x";
    is &r.tag, "x", "an attribute keeps what was stored";
    my $alias = &r;
    is $alias.tag, "x", "and a variable holds the same regex";
}

{
    my regex left { a }
    my regex right { a }
    &left does Plain;
    nok &right ~~ Plain, "another regex with the same body has no role";
}

grammar G { token TOP { <t>+ }; token t { \w } }
grammar H { token t { \w } }
{
    G.^lookup("t") does Tagged;
    is G.^lookup("t").hello, "hello from t", "a token looked up again has the role";
    nok H.^lookup("t") ~~ Tagged, "the token of another grammar has not";
    is G.parse("ab")<t>.elems, 2, "the grammar parses as before";
}

{
    my regex r { a }
    &r does Plain;
    my $match = "ba" ~~ &r;
    isa-ok $match, Match, "~~ gives a Match";
    is $match.from, 1, "at the right place";
    is ("b" ~~ &r).raku, "Nil", "a failed ~~ gives Nil";
    ok "b" !~~ &r, "!~~";
    is ~"ba".match(&r), "a", ".match";
    is "ba".subst(&r, "x"), "bx", ".subst";
    is-deeply "bab".split(&r).List, ("b", "b"), ".split";
    is-deeply "aba".comb(&r).List, ("a", "a"), ".comb";
    ok "ba".contains(&r), ".contains";
    is "ba".trans(&r => "x"), "bx", ".trans";
    is-deeply <a b>.grep(&r).List, ("a",), ".grep";
    is <b a>.first(&r), "a", ".first";
    is ~("ba" ~~ /b <r>/), "ba", "a call by name";
}

{
    my $r = /a/ but Plain;
    is ~("ba" ~~ $r), "a", "~~ with an anonymous regex";
    is ~("ba" ~~ /b $r/), "ba", "interpolated";
    is ~("ba" ~~ /b <$r>/), "ba", "in an assertion";
    my @a = $r, "z";
    is ~("ba" ~~ /b @a/), "ba", "an element of an interpolated array";
    is ~("ba" ~~ /b <@a>/), "ba", "an element of an array in an assertion";
    is-deeply "bab".split([$r, "z"]).List, ("b", "b"), "one of several splitters";
    (my $s = "ba") ~~ s/$r/y/;
    is $s, "by", "s///";
    my $i = rx:i/a/ but Plain;
    is ~("bA" ~~ $i), "A", "adverbs are kept";
}

{
    my regex r { a }
    my $r = &r;
    ok "ba".contains(&r), ".contains with a named regex";
    is ~("ba" ~~ /b $r/), "ba", "a variable that holds a named regex, interpolated";
    my @a = &r, "z";
    is ~("ba" ~~ /b <@a>/), "ba", "a named regex in an array";
}

{
    my $r = /a/ but role { method ACCEPTS($) { True } };
    ok "zzz" ~~ $r, "an ACCEPTS of the role decides";
    is ~"ba".match($r), "a", "but .match still uses the regex";
}
