use Test;

# `$acc++` on an untyped `my` local from a `for` body (#19785): the step
# takes the narrow int arm and no longer mirrors the variable into the env,
# so everything that reads it afterwards, by slot or by name, must still see
# each step. Expected values are rakudo's.

plan 12;

sub count(@lines) { my $acc = 0; for @lines -> $l { $acc++ if $l ~~ / \d / }; $acc }
is count(<a1 b c2 d e3>), 3, 'a counter in a for body';

sub after-last() { my $acc = 0; for ^5 -> $i { $acc++; last if $i == 2 }; $acc }
is after-last(), 3, 'last leaves the steps made';

sub through-eval() { my $acc = 0; for ^4 { $acc++ }; EVAL '$acc' }
is through-eval(), 4, 'EVAL reads the stepped value';

sub through-name() { my $acc = 0; for ^4 { $acc++ }; ::('$acc') }
is through-name(), 4, 'an indirect lookup reads it';

sub with-closure() { my $acc = 0; for ^3 { $acc++; my $f = { $acc++ }; $f() }; $acc }
is with-closure(), 6, 'a closure stepping the same variable';

sub mixed() { my $acc = 0; for ^3 { --$acc; ++$acc; $acc-- }; $acc }
is mixed(), -3, 'pre and post forms in both directions';

sub nested() { my $acc = 0; for ^3 { $acc++; for ^2 { $acc++ } }; $acc }
is nested(), 9, 'nested for bodies';

sub leave-phaser() { my $acc = 0; for ^3 { $acc++; LEAVE { $acc += 10 } }; $acc }
is leave-phaser(), 33, 'a LEAVE phaser sees and updates it';

sub promote() { my $acc = 9223372036854775806; for ^3 { $acc++ if 'a' ~~ /a/ }; $acc }
is promote(), 9223372036854775809, 'a step past the i64 range promotes';

sub string() { my $acc = 'Az'; for ^3 { $acc++ if 'a' ~~ /a/ }; $acc }
is string(), 'Bc', 'a Str is stepped as a string';

sub undefined() { my $acc; for ^2 { $acc++ }; $acc }
is undefined(), 2, 'an undefined variable starts from 0';

sub inner-sub() { my $acc = 0; sub peek { $acc }; for ^3 { $acc++ }; peek() }
is inner-sub(), 3, 'an inner sub reads the stepped value';
