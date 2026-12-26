use Test;

# The declarations a pattern starts with run for every position the match is
# tried at, and what they declare is the block's after the match.

plan 25;

{
    "xxa" ~~ / :my $n = 1; { $n++ } a /;
    is $n, 2, 'a failed start leaves nothing behind';
    my $m = "xxa" ~~ / :my $k = 1; { $k++ } a { make $k } /;
    is $m.made, 2, 'nor in what the pattern makes';
    my $runs = 0;
    "xxa" ~~ / :my $i = $runs++; a /;
    is $runs, 3, 'the initializer runs at each start';
    is $i, 2, 'the variable holds its last value';
    "xxb" ~~ / :my $j = $runs++; a /;
    is $runs, 7, 'also when nothing matches';
    is $j, 6, 'and the variable is set all the same';
}
{
    "xxa" ~~ / :my $n = 1; :my $m = $n + 1; { $m++ } a /;
    is $m, 3, 'two declarations';
    "xxa" ~~ / :my @a = 1; { @a.push(2) } a /;
    is-deeply @a, [1, 2], 'an array';
    "xxa" ~~ / :i :my $i = 1; { $i++ } A /;
    is $i, 2, 'behind an adverb';
    "xxa" ~~ / :our $o = 1; { $o++ } a /;
    is $o, 2, ':our';
    my $seen;
    "xxa" ~~ / :my $*d = 1; { $*d++ } a { $seen = $*d } /;
    is $seen, 2, 'a dynamic variable';
    "xxa" ~~ / ^ :my $f = 1; { $f++ } x /;
    is $f, 2, 'behind an anchor';
}

# Without an initializer there is nothing to run.
{
    "xxa" ~~ / :my %h; { %h{%h.elems}++ } a /;
    is %h.elems, 3, 'a hash without an initializer keeps what failed starts put in';
    "xa" ~~ / :my @a; { @a.push(1) } x /;
    is-deeply @a, [1], 'an array is filled after the match';
    "xa" ~~ / :my @b = (); { @b.push(1) } x /;
    is-deeply @b, [1], 'also one that starts empty';
    "xa" ~~ / :my @c; { @c.push(1) } b /;
    is @c.elems, 3, 'also after a failed match';
}

# Who reads the variables.
{
    given "xxa" {
        when / :my $n = 1; { $n++ } a / { is $n, 2, 'the block of a when' }
    }
    given "xa" {
        when / x :my $n = 5; a / { is $n, 5, '... of a :my inside the pattern' }
    }
    given "xa" {
        when / :my $n = 5; b / { flunk 'no match' }
        default { is $n, 5, 'the clause after a failed one' }
    }
    for <xa> {
        when / x (.) :my $n = 5; / { is "$n$0", '5a', 'a when in a loop' }
    }
    is "xxa".subst(/ :my $s = 1; { $s++ } a /, { $s }), 'xx2', 'the block of .subst';
    is "xaxa".subst(/ :my $g = 1; { $g++ } a /, { $g }, :g), 'x2x2', '... with :g';
    my $str = "xxa";
    $str ~~ s/ :my $r = 1; { $r++ } a /{ $r }/;
    is $str, 'xx2', 'the replacement of s///';
    my regex t { :my $q = 1; { $q++ } a { make $q } };
    is ("xxa" ~~ &t).made, 2, 'a named regex as the matcher';
}

dies-ok { "xa" ~~ / :my $n = die("no"); a / }, 'an initializer that dies ends the match';
