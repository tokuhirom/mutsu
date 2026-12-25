use v6.d;
use Test;

# A variable bound (`:=`) in the body of a loop keeps its value when a `take`
# in the loop hands a value to the reader and goes on later (HomoGlypher).

plan 8;

sub read-lazily(\seq) { my @got; for seq { @got.push: $_ }; @got.join(' ') }

is read-lazily(lazy gather { for 1, 2 -> $m { my $from := $m + 0; for 3, 4 -> $t { take 0; take "$from$t" } } }),
    '0 13 0 14 0 23 0 24', 'nested for';
is read-lazily(lazy gather { for 1, 2 -> $m { { my $from := $m + 0; take 0; take $from } } }),
    '0 1 0 2', 'a block in a for';
is read-lazily(lazy gather { my $i = 0; while $i < 2 { my $from := $i + 5; take 0; take $from; $i++ } }),
    '0 5 0 6', 'while';
is read-lazily(lazy gather { loop (my $i = 0; $i < 2; $i++) { my $from := $i + 5; take 0; take $from } }),
    '0 5 0 6', 'loop';
is read-lazily(lazy gather { for ^2 -> $i { given 5 { my $from := $i + 5; for ^2 { take 0; take $from } } } }),
    '0 5 0 5 0 6 0 6', 'given and for';

sub walk($done, $todo) {
    if !$todo { take $done; return }
    for (a => <x y>, b => <z q>) -> $m {
        my $from := $m.key;
        next unless $todo.starts-with($from);
        for $m.value.list -> $to { walk($done ~ $to, $todo.substr($from.chars)) }
    }
}
is read-lazily(lazy gather walk('', 'ab')), 'xz xq yz yq', 'a routine that calls itself';

my $died = False;
for lazy gather { for 1, 2 { my $c := 3; take 0; try { $c = 4; CATCH { default { $died = True } } }; take $c } } { }
ok $died, 'the binding is still readonly after the pause';

my $outer = 1;
for lazy gather { for 1, 2 { my $outer := 7; take $outer; take $outer } } { $outer = $_ }
is $outer, 7, 'an outer variable of that name stays writable';
