use Test;

# Where the error of an unfinished declaration or loop points: the excerpt in
# front of the marker is compared, in addition to the message.

sub report(Str $code, Str $message, Str $pre) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    subtest $code.raku, {
        plan 2;
        is ($error.?message // '').words.join(' '), $message, 'message';
        is ($error.?pre // '').subst('<BOL>', ''), $pre, 'place';
    }
}

my $term = 'Term definition requires an initializer';
report 'my \x;', $term, 'my \x';
report 'my $a = 1; my \x; say 2', $term, 'my $a = 1; my \x';
report 'class A { my \x }', $term, 'class A { my \x';
report 'our \x', $term, 'our \x';
report 'my (\a, \b);', $term, 'my ';

my $repeat = 'Missing "while" or "until"';
report 'repeat { 1 }', $repeat, 'repeat { 1 }';
report 'repeat { 1 }; say 2', $repeat, 'repeat { 1 }';
report 'my $a = 1; repeat { 1 } if 1', $repeat, 'my $a = 1; repeat { 1 }';

report 'loop (1 2;;) { }', 'Malformed loop spec', 'loop (1';
report 'loop (1; 2 3; 4) { }', 'Malformed loop spec', 'loop (1; 2';
report 'loop (1; 2; 3 4) { }', 'Malformed loop spec', 'loop (1; 2; 3';

my @seen;
loop (my $i = 0, my $j = 5; $i < 2 ; $i++ , $j-- ) { @seen.push: $i + $j }
is-deeply @seen, [5, 5], 'a loop with blanks around its separators';

done-testing;
