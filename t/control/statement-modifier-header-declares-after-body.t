use v6;
use Test;

# The body of a statement with a modifier stands before the header that
# declares a variable, and a `loop` block takes no signature (#24325).

plan 33;

sub refused($code, $message) {
    my $ran = False;
    my $*RAN = -> { $ran = True };
    try EVAL '$*RAN(); ' ~ $code;
    my $error = $!;
    subtest $code, {
        plan 2;
        nok $ran, 'nothing ran';
        ok $error.message.subst(/\s+/, ' ', :g).starts-with($message), 'the message';
    }
}

for 'say $x if my $x = 5', 'say $x with my $x = 5', 'say $x for my $x = 5', 'say $x given my $x = 5',
    'say $x while (my $x = 5) && !$++', 'say $x unless my $x = 0', 'say $x if (my $x = 5) > 3',
    '{ say $x } if my $x = 5', 'say "$x" if my $x = 5', '$x.say if my $x = 5', '$x = 3 if my $x = 5',
    'my $y = $x if my $x = 5', 'say $x if (my ($x, $y) = 1, 2)', 'say $x if "a" ~~ /:my $x = 3; a/',
    'sub f { say $x if my $x = 5 }'
{
    refused $_, q[Variable '$x' is not declared.];
}
refused 'say @x for my @x = 5', q[Variable '@x' is not declared.];

is EVAL('my @r; @r.push($_) for my @x = 5, 6; (@r, @x).flat.join(",")'), '5,6,5,6', 'the header is in scope after it';
is EVAL('my $x = 3; my $r; $r = $x if my $x = 5; $x'), 5, 'a variable declared before it is fine';
is EVAL('my $r = 0; $r = $_ with my $x = 7; $r + $x'), 14, 'the topic of the header';

sub no-signature($placeholder) {
    "Placeholder variable '$placeholder' may not be used here because the surrounding block does not take a signature."
}
refused 'loop { $:a; last }', no-signature('$:a');
refused 'loop { $^a; last }', no-signature('$^a');
refused 'loop { @_; last }', no-signature('@_');
refused 'loop (;;) { %_; last }', no-signature('%_');
refused 'loop (my $i = 0; $i < 1; $i++) { say $^a }', no-signature('$^a');
refused '{ loop { $^a; last } }(1)', no-signature('$^a');
refused 'sub f { loop { $:a; last } }', no-signature('$:a');
refused 'do loop { $^a; last }', no-signature('$^a');

is EVAL('sub f { my $n = @_; my $r; loop { $r = @_.elems; last }; $r }; f(1, 2)'), 2, 'the @_ a routine has read';
is EVAL('my class A { method m { my $r; loop { $r = %_<a>; last }; $r } }; A.m(:a(4))'), 4, 'the %_ of a method';
is EVAL('my $r; loop { my &c = { $^a }; $r = c(4); last }; $r'), 4, 'a closure in the loop';
is EVAL('my $r; loop { for 1 { $r = $^a }; last }; $r'), 1, 'a for in the loop';
is EVAL('my $r; while 1 { $r = $^a; last }; $r'), 1, 'while takes one';
is EVAL('my $r; repeat { $r = $^a.gist; last } while 1; $r'), '(Mu)', 'and so does repeat';
