use Test;

# Assigning to an object hash through an accessor keeps the key objects.
plan 9;

class M is rw { has %.hash{Any} }
my @key = 1, 2;
my %key = x => 1;

for 'grep', { .hash .= grep: { True } },
    'map', { .hash .= map: { $_ } },
    'pairs', { .hash = .hash.pairs },
    'copy', { my %h{Any} = .hash; .hash = %h } -> $name, &change {
    my $m = M.new;
    $m.hash{$@key} = 4;
    $m.hash{$%key} = 5;
    change($m);
    is $m.hash{$@key}, 4, "$name keeps an Array key";
    is $m.hash{$%key}, 5, "$name keeps a Hash key";
}
my $m = M.new;
$m.hash{3} = 4;
$m.hash .= grep: { True };
isa-ok $m.hash.keys.head, Int, 'an Int key stays an Int';
