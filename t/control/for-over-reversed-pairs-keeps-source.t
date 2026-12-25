use Test;

# A loop over `@a.pairs.reverse` or `.sort` wrote the pairs back into `@a`.
# Each row is a program and what it prints.

my @rows =
    ｢my @c = 1,2; .value.Str for @c.pairs.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .value.Str for @c.pairs.reverse; say @c.map({ $_ })｣ => ｢(1 2)｣,
    ｢my @c = 1,2; .value.Str for @c.pairs.reverse; say @c[0]｣ => ｢1｣,
    ｢my @c = 1,2; .value for @c.pairs.reverse; say @c[0]｣ => ｢1｣,
    ｢my @c = 1,2; .value.Str for @c.pairs; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; for @c.pairs.reverse { .value.Str }; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; for @c.pairs.reverse { .value }; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; for @c.pairs.reverse { .foo if 0 }; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.pairs.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .key.Str for @c.pairs.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .key.Str for @c.pairs.sort; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .key.Str for @c.antipairs.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.map(* + 1).reverse; say @c｣ => ｢[1 2]｣,
    ｢my %c = a=>1; .value.Str for %c.pairs.reverse; say %c｣ => ｢{a => 1}｣,
    ｢my @c = 1,2; .value.Str for @c.pairs.reverse.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; $_.value.Str for @c.pairs.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .value = 7 for @c.pairs.reverse; say @c｣ => ｢[7 7]｣,
    ｢my @c = 1,2; .value++ for @c.pairs.sort; say @c｣ => ｢[2 3]｣,
    ｢my @c = 1,2; for @c.kv.reverse -> $v, $k { $v.Str }; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; for @c.kv.reverse { .Str }; say @c｣ => ｢[1 2]｣,
    ｢my %c = a=>1; for %c.kv.reverse { .Str }; say %c｣ => ｢{a => 1}｣,
    ｢my %c = a=>1; .value++ for %c.pairs.sort; say %c｣ => ｢{a => 2}｣,
    ｢my @c = 1,2; for @c.pairs.reverse -> $p { $p.value++ }; say @c｣ => ｢[2 3]｣,
    ｢my @c = 1,2; .key.Str for (@c.pairs).reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .key.Str for @c.pairs.values.reverse; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .key.Str for @c.pairs.values; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.kv.values; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.kv.kv; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.pairs.pairs; say @c｣ => ｢[1 2]｣,
    ｢my @c = 1,2; .Str for @c.values.pairs; say @c｣ => ｢[1 2]｣,
    ｢my @c = 3,1,2; .Str for @c.sort; say @c｣ => ｢[3 1 2]｣,
    ｢my @c = 3,1,2; $_++ for @c.sort; say @c｣ => ｢[4 2 3]｣,
    ｢my $p = a => [1,2]; .Str for $p.value.reverse; say $p｣ => ｢a => [1 2]｣,
    ｢my $p = a => [1,2]; .Str for $p.value.pairs; say $p｣ => ｢a => [1 2]｣,
    ｢my $p = a => [1,2]; .Str for $p.value.pairs.reverse; say $p｣ => ｢a => [1 2]｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close).trim, .value, .key;
}
