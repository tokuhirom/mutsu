use Test;

# `.gist` and `say` read only the elements they show, so a list that never
# ends but does not say it is lazy can be printed.
plan 11;

sub counting() { gather { my $i = 0; loop { take $i++ } } }

my $seen = 0;
sub noted() { gather { for ^500 { $seen++; take $_ } } }

my $g = counting;
ok $g.gist.starts-with('(0 1 2 '), '.gist of an endless gather';
ok $g.gist.ends-with('98 99 ...)'), 'shows 100 elements';
is $g[^3], (0, 1, 2), 'which stays readable';
ok counting().gist.ends-with('99 ...)'), 'the same without a variable';

my $s = (1, * × 2 ... 100);
ok $s.gist.starts-with('(1 2 4 8 '), 'a sequence that steps over its endpoint';
ok $s.gist.ends-with(' ...)'), 'goes on';

ok noted().gist.ends-with('99 ...)'), 'a long gather';
ok $seen < 500, 'is not run to its end';
is (gather { take $_ for ^3 }).gist, '(0 1 2)', 'a short one is shown whole';
is (gather { take $_ for ^100 }).gist.words.elems, 100, 'as is one of 100 elements';

my $proc = run $*EXECUTABLE, '-e', 'say gather { my $i = 0; loop { take $i++ } }', :out;
ok $proc.out.slurp(:close).trim.ends-with('99 ...)'), 'say prints it';
