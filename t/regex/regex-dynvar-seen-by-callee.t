use Test;

# A regex's `:my $*x` is visible in the regexes it calls, whether or not a
# grammar is being parsed (#24353).

plan 11;

{
    my @seen;
    my regex y { b { @seen.push($*d) } }
    my regex x { :my $*d = 4; <y> }
    ok "b" ~~ /^ <x> $/, 'a lexical regex with a dynamic variable matches';
    is-deeply @seen, [4], 'the regex it calls sees the variable';
    is "xbxb".subst(/<x>/, "-", :g), 'x-x-', '... in a global substitution';
}

{
    my @seen;
    my regex y { b { @seen.push($*d) } }
    my regex x { a [ ',' :my $*d = 2; <y> ]? }
    ok "a,b" ~~ /^ <x> $/, 'a declaration inside a group';
    is-deeply @seen, [2], '... is initialized when the group is reached';
}

{
    my regex e { a <?{ $*q == 1 }> }
    my regex o { :my $*q = 1; <e>+ a }
    ok "aaa" ~~ /^ <o> $/, 'the callee keeps the variable when it is entered again';
}

{
    my $*c = 9;
    my @seen;
    my regex y { b { @seen.push($*c) } }
    my regex x { :my $*c = 2; <y> }
    ok "b" ~~ /^ <x> { @seen.push($*c) } $/, 'a variable of the same name outside';
    is-deeply @seen, [2, 9], '... is hidden only while the regex runs';
    is $*c, 9, '... and keeps its value';
}

{
    my @seen;
    my grammar G {
        my regex y { b { @seen.push($*d) } }
        my regex x { :my $*d = 4; <y> }
        token TOP { <x> }
    }
    ok G.parse("b"), 'a lexical regex of a grammar';
    is-deeply @seen, [4], '... declares its own variable too';
}
