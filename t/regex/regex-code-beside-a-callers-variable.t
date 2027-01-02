use Test;

# Code of a stored regex, a token or a grammar writes the variable of the scope
# it stands in. The routine that runs the match may have a variable or a
# parameter of the same name, which is left alone.

plan 33;

my $n = 2;
my $r = /x { $n++ }/;
my token t { x { $n++ } }
grammar G { token TOP { x { $n++ } } }
grammar A { token TOP { x <?{ $n++; 1 }> } }
grammar S { token TOP { x { $n = 30 } } }

sub own($m) { my $n = 50; $m(); $n }
sub regex-own { my $n = 50; "x" ~~ $r; $n }
sub regex-parameter($n) { "x" ~~ $r; $n }
sub token-own { my $n = 50; "x" ~~ /<t>/; $n }
sub token-parameter($n) { "x" ~~ /<t>/; $n }
sub grammar-own { my $n = 50; G.parse("x"); $n }
sub grammar-parameter($n) { G.parse("x"); $n }
sub assertion-own { my $n = 50; A.parse("x"); $n }
sub assertion-parameter($n) { A.parse("x"); $n }
sub store-parameter($n) { S.parse("x"); $n }

is regex-own(), 50, 'a regex beside a variable';
is $n, 3, '... writes its own';
is regex-parameter(50), 50, 'a regex beside a parameter';
is $n, 4, '... writes its own';
is token-own(), 50, 'a token beside a variable';
is $n, 5, '... writes its own';
is token-parameter(50), 50, 'a token beside a parameter';
is $n, 6, '... writes its own';
is grammar-own(), 50, 'a grammar beside a variable';
is $n, 7, '... writes its own';
is grammar-parameter(50), 50, 'a grammar beside a parameter';
is $n, 8, '... writes its own';
is assertion-own(), 50, 'an assertion beside a variable';
is $n, 9, '... writes its own';
is assertion-parameter(50), 50, 'an assertion beside a parameter';
is $n, 10, '... writes its own';
is store-parameter(50), 50, 'an assignment beside a parameter';
is $n, 30, '... writes its own';

my @seen;
for 50 -> $n { G.parse("x"); @seen.push: $n }
is-deeply @seen, [50], 'a grammar beside a loop parameter';
is $n, 31, '... writes its own';

# A variable that is read-only where the code stands stays so.
sub read-only($n) { "x" ~~ /x { $n = 9 }/; $n }
dies-ok { read-only(3) }, 'a parameter around the regex cannot be written';
sub read-only-token($n) { my token t { x { $n = 9 } }; "x" ~~ /<t>/; $n }
dies-ok { read-only-token(3) }, '... nor one around a token';

# The same in an EVAL.
is-deeply (EVAL q:to/END/), (50, 9), 'in an EVAL, beside a variable';
    sub h($t) { my $v = 50; "x" ~~ $t; $v }
    my $v = 2;
    my $t = /x { $v = 9 }/;
    (h($t), $v)
    END
is-deeply (EVAL q:to/END/), (50, 9), '... beside a parameter';
    sub h($t, $v) { "x" ~~ $t; $v }
    my $v = 2;
    my $t = /x { $v = 9 }/;
    (h($t, 50), $v)
    END
is-deeply (EVAL q:to/END/), (7, 9), '... and a later assignment stays inside';
    sub h($t) { my $v = 50; "x" ~~ $t; $v = 7; $v }
    my $v = 2;
    my $t = /x { $v = 9 }/;
    (h($t), $v)
    END
is-deeply (EVAL q:to/END/), (50, 50, 4), '... matching twice';
    sub h($t) { my $v = 50; "x" ~~ $t; my $a = $v; "x" ~~ $t; ($a, $v) }
    my $v = 2;
    my $t = /x { $v++ }/;
    (|h($t), $v)
    END
is-deeply (EVAL q:to/END/), (50, 9), '... in a method';
    class H { method h($t) { my $v = 50; "x" ~~ $t; $v } }
    my $v = 2;
    my $t = /x { $v = 9 }/;
    (H.h($t), $v)
    END
is-deeply (EVAL q:to/END/), (50, 9), '... with .subst';
    sub h($t) { my $v = 50; "ax".subst($t, "y"); $v }
    my $v = 2;
    my $t = /x { $v = 9 }/;
    (h($t), $v)
    END
is-deeply (EVAL q:to/END/), (50, 9), '... with a token';
    my $v = 2;
    my token t { x { $v = 9 } }
    sub h { my $v = 50; "x" ~~ /<t>/; $v }
    (h(), $v)
    END
is-deeply (EVAL q:to/END/), (50, 3), '... with a grammar and a parameter';
    my $v = 2;
    grammar K { token TOP { x { $v++ } } }
    sub h($v) { K.parse("x"); $v }
    (h(50), $v)
    END
is-deeply (EVAL q:to/END/), (50, 9), '... a variable of a sub around the regex';
    sub h($t) { my $v = 50; "x" ~~ $t; $v }
    sub g { my $v = 2; my $t = /x { $v = 9 }/; (h($t), $v) }
    g()
    END
is-deeply (EVAL q:to/END/), (9, 10), '... where the match is beside the regex';
    my $v = 2;
    "x" ~~ /x { $v = 9 }/;
    my $w = $v;
    sub k { "x" ~~ /x { $v++ }/ }
    k();
    ($w, $v)
    END

is own({ G.parse("x") }), 50, 'a grammar run by a closure';
