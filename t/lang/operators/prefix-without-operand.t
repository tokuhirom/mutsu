use Test;

# A prefix operator with nothing to apply to, and braces that never close, are
# named; so is what rakudo refuses before the program runs.

plan 34;

sub refusal(Str $code) {
    try EVAL "\$*RAN = True; $code";
    $! ?? $!.message !! ''
}

for 'say + ;' => '+', 'say - ;' => '-', 'say ! ;' => '!', 'say ? ;' => '?',
    'say ~ ;' => '~', 'say | ;' => '|', 'say ++ ;' => '++', 'say +^ ;' => '+^',
    'say so ;' => 'so', 'say not ;' => 'not', '(-)' => '-', 'my $x = ! ;' => '!',
    'my @a = ~ ;' => '~', 'my $x = 1 + - ;' => '-', 'say 1, +' => '+',
    'my &f; f(+)' => '+', '{ - }' => '-' {
    my $*RAN = False;
    ok refusal(.key).starts-with("Prefix {.value}"), "{.key}: the prefix is named";
}

is refusal('my $x = {a => 1'), 'Missing block', 'a hash that never closes';
is refusal('my $x = {a => 1, b => {c => 2}'), 'Missing block', 'an outer hash that never closes';

for '1.2.3', "'a'.3", 'my $x = 1; $x.3', '(1, 2).0' -> $code {
    my $*RAN = False;
    is refusal($code), 'Malformed postfix call', "$code: a method name starts with no digit";
    nok $*RAN, "$code: before the run";
}

{
    my $*RAN = False;
    is refusal('enum E (:p(3), "q", :r<z>)'),
        'Type check failed in enum E::r definition; expected Int but got Str ("z")',
        'an enum of integers with a string';
    nok $*RAN, 'before the run';
    is refusal('enum F (a => "x", b => 2)'),
        'Type check failed in enum F::b definition; expected Str but got Int (2)',
        'an enum of strings with an integer';
}

{
    my $*RAN = False;
    is refusal('$~nope'), "No grammar is known for slang 'nope'", 'an unknown slang';
    nok $*RAN, 'before the run';
}

enum G (a1 => 1, b1 => -2, 'c1');
is c1.value, -1, 'an enum with a negative value';
is (try { proceed; 1 }) // $!.message, 'proceed without when clause', 'proceed outside a when';
