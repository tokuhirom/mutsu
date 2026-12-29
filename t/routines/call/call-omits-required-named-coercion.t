use Test;

# A call that omits a required named parameter is refused at compile time
# unless a parameter the optimizer does not judge (a coercion type, a smiley,
# `is rw`, `&`) comes no later than the missing one (#25519).

plan 20;

sub at-run-time(Str $code, Str $message, Str $what) {
    try EVAL $code;
    is $!.message, $message, $what;
}
sub at-compile-time(Str $code, Str $what) {
    try EVAL $code;
    like $!.message, /'will never work with declared signature'/, $what;
}
my $missing = "Required named parameter 'n' not passed";

{
    sub required($t, Int() :$n!) { $n + 1 }
    try { required(1) }
    is $!.^name, 'X::AdHoc', 'the program compiles and the call dies when it runs';
}
at-run-time 'sub r($t, Int() :$n!) { }; r(1)', $missing, 'Int() :$n!';
at-run-time 'sub r($t, Int(Str) :$n!) { }; r(1)', $missing, 'Int(Str) :$n!';
at-run-time 'sub r(Int() :$n!) { }; r()', $missing, 'without a positional';
at-run-time 'sub r($t, Int() :n($m)!) { }; r(1)', $missing, 'under another name';
at-run-time 'sub r($t, Int() :$n! is copy) { }; r(1)', $missing, 'is copy';
at-run-time 'sub r($t, Int:D :$n!) { }; r(1)', $missing, 'Int:D :$n!';
at-run-time 'sub r($t, :&n!) { }; r(1)', $missing, ':&n!';
at-run-time 'sub r($t, :n(&q)!) { }; r(1)', $missing, ':n(&q)!';
at-run-time 'sub r($t, :$n! is rw) { }; r(1)', $missing, 'is rw';
at-run-time 'sub r($t, Int() :$k, :$n!) { }; r(1)', $missing, 'an optional coercion ahead';
at-run-time 'sub r(Int() $t, :$n!) { }; r(1)', $missing, 'a positional coercion ahead';
at-run-time 'sub r($t, Int() :$n!) { }; r(1, 2)',
    'Too many positionals passed; expected 1 argument but got 2', 'a surplus positional';

at-compile-time 'sub r($t, Int :$n!) { }; r(1)', 'Int :$n! is judged';
at-compile-time 'sub r($t, :$n!) { }; r(1)', ':$n! is judged';
at-compile-time 'sub r($t, Int:_ :$n!) { }; r(1)', 'Int:_ :$n! is judged';
at-compile-time 'sub r(Int:_ $x) { }; r("a")', 'Int:_ $x is judged';
at-compile-time 'sub r($t, :$m!, Int() :$n!) { }; r(1)', 'the coercion after the missing one';
at-compile-time 'sub r($t, :$k, :$n!) { }; r(1)', 'a plain optional ahead';
at-compile-time 'sub r(Int $t, Int() :$n!) { }; r("a")', 'a wrong type ahead of the coercion';
