# A string EVAL of an expression that names nothing (ADR-23291): the values,
# exceptions and side effects are those of any other EVAL.
use Test;
use MONKEY-SEE-NO-EVAL;

sub postfix:<!>(Int $n) { [*] 1 .. $n }

my @values =
    '3'                   => 3,
    '3+4'                 => 7,
    '3 + 4 * 5'           => 23,
    '-(1+2)*3'            => -9,
    '2**100'              => 1267650600228229401496703205376,
    '1/3'                 => 1/3,
    '3e0-4e0/5e0**2e0'    => 2.84e0,
    '.5'                  => .5,
    '3 < 4'               => True,
    '7 %% 2'              => False,
    '+^5'                 => -6,
    '!3'                  => False,
    '3 ?? 4 !! 5'         => 4,
    '(1,2,3)'             => (1, 2, 3),
    "3\n+4"               => 7,
    '4!'                  => 24,
    '3! + 4! * 2'         => 54,
    '3!!'                 => 720,
;

my @errors =
    '3+'     => X::Comp,
    '3 4'    => X::Syntax::Confused,
    '(3'     => X::Comp,
    '3 @'    => X::Comp,
;

plan 2 * @values + 2 * @errors + 11;

for @values {
    is-deeply .key.EVAL, .value, "{.key.raku}.EVAL";
    is-deeply (EVAL .key), .value, "EVAL {.key.raku}";
}
for @errors {
    throws-like { .key.EVAL }, .value, "{.key.raku}.EVAL throws";
    throws-like { EVAL .key }, .value, "EVAL {.key.raku} throws";
}

throws-like { '1 div 0'.EVAL.Str }, X::Numeric::DivideByZero, 'a division by zero';
fails-like { '10 / 0e0'.EVAL }, X::Numeric::DivideByZero, 'a failure the compiler folds';
throws-like { '1 + 10 / 0e0'.EVAL }, X::Numeric::DivideByZero, '... throws where it is used';
throws-like { '(1/0)'.EVAL.Str }, X::Numeric::DivideByZero, 'a zero denominator';

{
    $_ = 'topic';
    '3+4'.EVAL;
    '4!'.EVAL;
    is $_, 'topic', 'the caller\'s topic is untouched';
}

{
    my $calls = 0;
    sub postfix:<¡>($n) { ++$calls; die "boom $n" }
    # The source is not ASCII, so this one takes the full path.
    throws-like { '3¡'.EVAL }, X::AdHoc, message => 'boom 3';
    is $calls, 1, 'an operator that dies runs once';
}

{
    my $calls = 0;
    sub postfix:<!!!>($n) { ++$calls; die "boom $n" }
    throws-like { '3!!!'.EVAL }, X::AdHoc, message => 'boom 3';
    is $calls, 1, 'an ASCII operator that dies runs once';
}

{
    sub infix:<+>(Int $a, Int $b) { "$a plus $b" }
    is '5+3'.EVAL, '5 plus 3', 'an overridden built-in operator is used';
}
is '5+3'.EVAL, 8, '... and only in its scope';
