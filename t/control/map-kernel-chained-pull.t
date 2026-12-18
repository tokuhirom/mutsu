# A `.grep` / `.map` chained after another is pulled a chunk at a time over a
# feed, whose held list starts empty. The callback kernels (`vm_map_kernel`)
# count the elements a pull asks for, so the chain compiles them too; the
# answers must match the generic path and rakudo.
use Test;

plan 2;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-chained-map-grep.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    $proc.out.slurp(:close)
}

my $on = transcript({});
my $off = transcript({ MUTSU_KERNEL => 'off' });

is $on, "6666699999\n10000\n9223372036854776400\n250500\n", 'the chains answer as rakudo';
is $off, $on, 'the generic path agrees';
