use Test;

# A `my $*x` in a `try`, a `react` or a `once` block ends with the block (#24124).

sub seen { $*x // 'none' }

try { my $*x = 3; is seen, 3, 'a try block: inside' }
is seen, 'none', 'and after it';

try { my $*x = 3; die 'oops' }
is seen, 'none', 'after a try block that died';

is (try { my $*x = 3; seen }), 3, 'the value of the block';
is seen, 'none', 'and after it';

try {
    my $*x = 3;
    CATCH { default { is seen, 3, 'the handler sees it' } }
    die 'oops';
}
is seen, 'none', 'after a block with a handler';

try { my ($*x, @*y) = 3, 4; is seen, 3, 'a list declaration: inside' }
is seen, 'none', 'and after it';
is (@*y // 'none'), 'none', 'the array too';

sub leaves { try { my $*x = 3; return seen } }
is leaves, 3, 'a return out of the block';
is seen, 'none', 'and after it';

{
    my $*x = 1;
    try { my $*x = 3 }
    is seen, 1, 'an enclosing variable is seen again';
    try { $*x = 4 }
    is seen, 4, 'an assignment to it stays';
}

my $code;
try { my $*x = 3; $code = { seen } }
is $code(), 'none', 'a closure called later looks from its caller';

my @inside;
react { my $*x = 3; @inside.push: seen; whenever Supply.from-list(1, 2) { @inside.push: seen } }
is-deeply @inside, [3, 'none', 'none'], 'a react block, but not its whenever blocks';
is seen, 'none', 'and after it';

is (once { my $*x = 3; seen }), 3, 'a once block';
is seen, 'none', 'and after it';

try my $*late = 5;
is $*late, 5, 'a try without a block opens no scope';

done-testing;
