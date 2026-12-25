use v6;
use Test;

# `.match` and `.subst` set `$/` as `~~` does: in a scope that declares its
# own `$/` too, and when they do not match (#23678).

plan 26;

{
    sub in-loop  { my $/; for 42 { "foo".match(/foo/) }; $/ }
    sub in-if    { my $/; if 1 { "foo".match(/foo/) }; $/ }
    sub in-while { my $/; while $++ < 1 { "foo".match(/foo/) }; $/ }
    sub in-block { my $/; { "foo".match(/foo/) }; $/ }
    sub in-call  { my $/; my &c = { "foo".match(/foo/) }; c(); $/ }
    sub plain    { my $/; "foo".match(/foo/); $/ }
    sub dynamic  { my $/; my $m = 'match'; "foo"."$m"(/foo/); $/ }
    sub subst    { my $/; "foo".subst(/foo/, 'x'); $/ }
    sub mutate   { my $/; my $s = 'foo'; $s.subst-mutate(/foo/, 'x'); $/ }
    for (:&in-loop, :&in-if, :&in-while, :&in-block, :&in-call, :&plain, :&dynamic,
         :&subst, :&mutate) -> (:key($what), :value(&code)) {
        is code().Str, 'foo', "my \$/, $what";
    }
}

{
    sub failed { my $/ = 5; "foo".match(/bar/); $/ }
    is-deeply failed(), Nil, 'a failed match sets a declared $/ to Nil';
    class C { method match($x) { 1 } }
    sub other { my $/ = 5; C.match(3); $/ }
    is other(), 5, 'a user method named match leaves it alone';
    sub each { my $/; "a".match(/a/); my $r = "a".match(/a/).Str ~ $/.to; $r }
    is each(), 'a1', '$/ is set when the next operand reads it';
}

{
    "a".match(/(a)/);
    is $/.Str, 'a', 'a match sets $/';
    "a".match(/b/);
    is-deeply $/, Nil, 'a failed one resets it';
    is-deeply $0, Nil, 'and $0';
    "a" ~~ /a/;
    "a".match("z");
    is-deeply $/, Nil, 'a string that is not there';
    "a" ~~ /a/;
    "a".match(/a/, :pos(1));
    is-deeply $/, Nil, ':pos past the match';
    "a" ~~ /a/;
    "a".match(/a/, :c(1));
    is-deeply $/, Nil, ':c past the match';
    "a" ~~ /a/;
    "a".match(/a/, :nth(3));
    is-deeply $/, Nil, 'one :nth past the matches';
}

for (:g(\(/b/, :g)), :ov(\(/b/, :ov)), :ex(\(/b/, :ex)), :x(\(/a/, :x(3))), :nth(\(/a/, :nth(3, 4))))
        -> (:key($what), :value($args)) {
    "a" ~~ /a/;
    "a".match(|$args);
    is $/.elems, 0, "no match with :$what leaves an empty list";
}

{
    "a" ~~ /a/;
    "a".match(/b/, :g);
    ok $/ ~~ Positional, 'which is Positional';
    nok $/, 'and false';
}
