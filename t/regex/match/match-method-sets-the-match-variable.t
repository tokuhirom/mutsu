use Test;

# `.match` and the other methods that set the caller's `$/` set a `$/` the
# block declares too, and a match that fails clears it (#23678).

plan 19;

grammar G { token TOP { a } }

{
    my $/;
    "foo".match(/fo/);
    is ~$/, 'fo', '.match sets a declared $/';
    "bar".match(/(r)/);
    is ~$0, 'r', 'and its captures';
    "bar".match(/x/);
    nok $/, 'a failed .match clears it';
}
sub nested { my $/; for 42 { if 1 { "foo".match(/foo/) } }; ~$/ }
is nested(), 'foo', 'from a nested block';
sub by-parse { my $/; G.parse("a"); ~$/ }
is by-parse(), 'a', 'Grammar.parse';
sub by-subparse { my $/; G.subparse("ab"); ~$/ }
is by-subparse(), 'a', 'Grammar.subparse';
sub by-subst { my $/; "foo".subst(/o/, 'x'); ~$/ }
is by-subst(), 'o', '.subst';
sub by-subst-mutate { my $/; my $s = "foo"; $s.subst-mutate(/o/, 'x'); ~$/ }
is by-subst-mutate(), 'o', '.subst-mutate';
sub bound { my $/ = 7; my $x := $/; "ab".match(/b/); ~$x }
is bound(), 'b', 'a name bound to $/ sees the match';
sub own-match {
    my class A { method match($) { 1 } }
    my $/ = 7;
    $/ = 9;
    A.match(/b/);
    $/
}
is own-match(), 9, 'a user method named match leaves it alone';

# --- a failed match, with no $/ declared
{
    "foo" ~~ /(f)/;
    "foo".match(/x/);
    is-deeply $/, Nil, 'a failed .match clears $/';
    is-deeply $0, Nil, 'and $0';
}
{
    "foo" ~~ /f/;
    "foo".match("x");
    is-deeply $/, Nil, 'of a string';
}
for :g, :ov, :ex, :x(3) -> $adverb {
    "foo" ~~ /f/;
    "foo".match(/f <?{ False }>/, |$adverb);
    is $/.raku, '$( )', "with :{$adverb.key} it is the empty list";
}
"foo" ~~ /f/;
"foo".match(/o/, :nth(3));
is-deeply $/, Nil, 'with :nth of one index it is Nil';
"foo".match(/o/, :nth(3, 4));
is $/.raku, '$( )', 'with :nth of several it is the empty list';
