use Test;

# A BEGIN that calls a routine whose parameters are typed with a smiley
# (`Str:D`) or a coercion type (`Int(Cool)`) runs at parse time: the types it
# reaches are the core types they name (#20898).

plan 6;

multi sub infix:<~>(Str:D $l, 'x') { 'op' }
my $op;
BEGIN $op = 'a' ~ 'x';
is $op, 'op', 'an operator candidate typed Str:D';

sub definite(Int:D $n) { $n * 2 }
my $d;
BEGIN $d = definite(21);
is $d, 42, 'a sub typed Int:D';

sub coerced(Int(Cool) $n) { $n + 1 }
my $c;
BEGIN $c = coerced('41');
is $c, 42, 'a sub typed Int(Cool)';

sub both(Str:D(Cool:D) $s) { $s.chars }
my $b;
BEGIN $b = both(12345);
is $b, 5, 'a sub typed Str:D(Cool:D)';

# `MUTSU_TRACE=begin` would name a BEGIN kept in the prologue.
my $code = q:to/CODE/;
    sub f(Str:D $s, Int(Cool) $n) { $s x $n }
    my $s;
    BEGIN $s = f('ab', '2');
    say $s;
    CODE
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "abab\n", 'the BEGIN ran';
nok $proc.err.slurp(:close).contains('kept in the prologue'), 'no BEGIN is reported kept';
