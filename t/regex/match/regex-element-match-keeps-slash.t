use Test;

# A regex that is only a part of a test leaves the caller's `$/` alone
# (#24249): the elements `.grep` and `.first` read, a junction, a list, a Pair.

plan 24;

sub kept(&test) {
    "xx" ~~ /x/;
    test();
    ~$/
}

{
    "xx" ~~ /x/;
    is-deeply <a b>.grep(/b/).List, ("b",), '.grep matches';
    is ~$/, 'x', '.grep(/b/) keeps $/';
    is <a b>.first(/b/), "b", '.first matches';
    is ~$/, 'x', '.first(/b/) keeps $/';
    is-deeply (grep /b/, <a b>).List, ("b",), 'the sub grep matches';
    is ~$/, 'x', 'so does the sub grep';
    is-deeply <a b>.grep(/z/).List, (), 'a .grep without a match';
    is ~$/, 'x', 'does not clear $/';
    is-deeply <a b>.grep({ /b/ }).List, ("b",), 'a block that returns a regex';
    is ~$/, 'x', 'keeps $/';
    is-deeply <a b>.map(*.uc).grep(/B/).List, ("B",), '.grep on a lazy .map';
    is ~$/, 'x', 'keeps $/';
}

{
    "xx" ~~ /x/;
    ok "b" ~~ (/a/ | /b/), 'a junction of regexes matches';
    is ~$/, 'x', 'and keeps $/';
    ok ("a" | "b") ~~ /b/, 'a junction topic matches';
    is ~$/, 'x', 'and keeps $/';
    ok <a b> ~~ (/a/, /b/), 'a list of regexes matches';
    is ~$/, 'x', 'and keeps $/';
    ok %(a => "b") ~~ (a => /b/), 'a Pair with a regex matches';
    is ~$/, 'x', 'and keeps $/';
}

{
    for <a1 b2>.grep(/(\d)/) { is-deeply $0, Nil, 'no $0 from .grep' }
}

{
    my $seen;
    <a1 b2>.grep(/ (\d) { $seen = +$0 } /).elems;
    is $seen, 2, 'a code block in the regex still sees its own $0';
}

{
    "xx" ~~ /x/;
    my @a = <a b>.grep({ $_ ~~ /b/ or 0 });
    is-deeply @a, ["b"], 'a block that matches by itself';
}
