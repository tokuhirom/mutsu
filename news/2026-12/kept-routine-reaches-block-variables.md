# A routine kept by a trait handler shares its block's variables

A user `trait_mod:<is>` handler may keep the routine it is given and call it
later, as Test::Fuzz's `is fuzzed` does. When the sub was declared in a block,
the kept routine wrote variables of its own: in

    { my $n = 0; sub f is kept { ++$n }; %kept<f>(); say $n }

mutsu printed `0`, Rakudo prints `1`. The same went for a `&f` taken before the
variable's declaration ran (#23430).

A sub declared in the body of a loop or an `if` no longer shares a table with
the program's top-level subs either. `my $n = 1; sub g { $n }; for ^1 { my $n =
5; sub h { $n }; h() }; say g(), $n` printed `55` and now prints `11`.
