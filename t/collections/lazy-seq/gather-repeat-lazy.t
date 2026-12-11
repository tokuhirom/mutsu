use Test;

plan 11;

my $pulls = 0;
sub values-on-demand {
    gather {
        ++$pulls;
        take 1;
        ++$pulls;
        take 2;
    }
}

my @literal = values-on-demand() xx 2;
is $pulls, 0, 'a literal count does not run the gather body';
is @literal[0].^name, 'List', 'a repeated gather presents as a List';
is @literal[0][0], 1, 'the first repetition can pull its first element';
is $pulls, 1, 'reading one element pulls only that prefix';
is @literal[1][1], 2, 'the second repetition has its own producer';
is $pulls, 3, 'the second repetition did not resume the first producer';

my $count = 2;
my @dynamic = values-on-demand().List xx $count;
is $pulls, 3, 'a dynamic count preserves the laziness of an explicit List';
is @dynamic[1][0], 1, 'the repeated List still has its gather producer';

my $source = values-on-demand();
my @shared = $source xx 2;
is @shared[0][0], 1, 'repetition also works for an existing gather';
is @shared[1][1], 2, 'another repetition can resume the shared producer';
is $source[1], 2, 'the original Seq can read the shared cache';
