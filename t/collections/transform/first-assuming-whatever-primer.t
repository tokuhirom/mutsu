use Test;

# A `.assuming`-made matcher with a `*` primer gets the element in the
# primer's place, once (#20308): the `.first` row called it with the assumed
# arguments merged twice (`check(1, 2, 2)`, "Too many positionals").

plan 6;

sub check($a, $b) { $a == $b }
my @x = 1, 2, 3;
is @x.first(&check.assuming(*, 2)), 2, '.first with a primed matcher';
is (1, 2, 3).first(&check.assuming(*, 3)), 3, '... on a List';
my $colon = @x.first: &check.assuming: *, 1;
is $colon, 1, '... in the colon form';
is-deeply @x.grep(&check.assuming(*, 2)).List, (2,), '.grep with a primed matcher';

sub two($a, $b) { "$a$b" }
my &primed = &two.assuming(*, 'x');
is primed('a'), 'ax', 'a primed call passes each argument once';
is-deeply @x.map(&two.assuming(*, '!')).List, <1! 2! 3!>, '.map with a primed mapper';
