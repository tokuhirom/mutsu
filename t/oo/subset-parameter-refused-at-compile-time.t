use Test;

# A call that can never bind to a parameter typed by a subset is a compile
# error, which shows what the subset is made of (#24636).

sub refusal(Str $code --> Str) {
    try { $code.EVAL; CATCH { default { return .message } } }
    'runs'
}

my @refused =
    'my subset P of Int where * > 0; sub f(P $n) { 1 }; f "a"' => 'Int $n where { ... }',
    'my subset P of Int where * > 0; my subset Q of P where * > 5; sub f(Q $n) { 1 }; f "a"'
        => 'Int $n where { ... }',
    'my subset P of Numeric; sub f(P $n) { 1 }; f "a"' => 'Numeric $n where { ... }',
    'my subset P of Int where * > 0; sub f(P $n, Int $m) { 1 }; f 1, "a"' => 'Int $n where { ... }';

my @runs =
    'my subset P of Cool; sub f(P $n) { 1 }; f "a"',
    'my subset P where Int; sub f(P $n) { 1 }; f 1',
    'my subset P of Int; sub f(P() $n) { 1 }; f "1"',
    'my subset P of Int where * > 0; sub f(P $n) { 1 }; f 3';

# These are left to the binder.
my @bound =
    'my subset P of Int; sub f(P:D $n) { 1 }; f "a"',
    'my subset P of Int; sub f(P $n = 1) { 1 }; f "a"';

plan 2 * @refused + @bound + @runs;

for @refused -> (:key($code), :value($shown)) {
    my $message = refusal $code;
    like $message, /'will never work with declared signature'/, $code;
    ok $message.contains($shown), "... and shows $shown" or diag $message;
}
is refusal($_), 'runs', $_ for @runs;
like refusal($_), /'Type check failed in binding'/, $_ for @bound;
