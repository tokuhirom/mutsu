use Test;

# An `@`/`%` assignment in expression position (`(@a = gather { ... })`)
# stores the Seq's elements, as the statement form does (#21365, DBIish's
# `ok (@results = $sth.allrows)`). Expected answers are rakudo 2026.11's.

plan 6;

my @h = 1, 2;
my $m = 0;
ok (@h = gather { while $m < 3 { take $m++ } }), 'the assignment is truthy';
is-deeply @h, [0, 1, 2], '... and stores the gathered elements';

my @k;
is (@k = gather { take 1; take 2 }).elems, 2, 'its value is the stored array';

my %q;
is-deeply (%q = gather { take (a => 1) }), {a => 1}, 'a hash assignment from a gather';

my @m;
is (@m = (1..3).map(* * 2)).elems, 3, 'an array assignment from a .map Seq';
is-deeply @m, [2, 4, 6], '... stores its elements';
