use Test;

# ADR-19693 D1 (stage 4, B1): an element of a `*@v is raw` / `+@v is raw`
# parameter is the caller's own container, not a copy written back by name at
# exit. So a write through it is visible while the call still runs, survives
# a `die`, and is not lost when a closure or a `start` block makes it.
# Expected values are rakudo 2026.11's.

plan 12;

my $a = 1;
sub peek { $a }

sub during-star(*@v is raw) { @v[0] = 10; peek() }
is during-star($a), 10, '*@v is raw: the caller sees the write during the call';

sub during-plus(+@v is raw) { @v[0] = 20; peek() }
is during-plus($a, 5), 20, '+@v is raw, several arguments: seen during the call';

sub during-one(+@v is raw) { @v[0] = 30; peek() }
is during-one($a), 30, '+@v is raw, one argument: seen during the call';

my @arr = 1, 2;
sub apeek { @arr[1] }
sub adur-star(*@v is raw) { @v[1] = 40; apeek() }
is adur-star(@arr), 40, '*@v is raw over an array: the element is written in place';
sub adur-plus(+@v is raw) { @v[1] = 50; apeek() }
is adur-plus(@arr), 50, '+@v is raw over an array: the element is written in place';

sub dies-star(*@v is raw) { @v[0] = 42; die "x" }
try dies-star($a);
is $a, 42, '*@v is raw: a write before die stays';
sub dies-plus(+@v is raw) { @v[0] = 43; die "x" }
try dies-plus($a, 1);
is $a, 43, '+@v is raw: a write before die stays';

sub later(*@v is raw) { start { @v[0] = 77 } }
await later($a);
is $a, 77, 'a start block writing the element writes the caller variable';

my $c = 0;
sub clo(+@v is raw) { my &f = { @v[0] = 99 }; f() }
clo($c, 1);
is $c, 99, 'a closure writing the element writes the caller variable';

my int $n = 1;
sub nat(*@v is raw) { @v[0] = 5 }
nat($n);
is $n, 5, 'a native int variable is written';

sub bump(*@v is raw) { $_++ for @v }
my ($x, $y) = 1, 2;
bump($x, $y);
is "$x $y", '2 3', 'each variable is its own container';

sub relay(|c) { set-first(|c) }
sub set-first(+@v is raw) { @v[0] = 9 }
my $z = 1;
relay($z);
is $z, 9, 'a |c relay hands over the container';
