use Test;

# A block's own `$x` leaves an outer `$x` as writable, or as read-only, as it
# was before the block.

plan 17;

my $x = 5;

sub in-if      { if 1 { my $x := 3 }; $x = 10; $x }
sub in-block   { { my $x := 3 }; $x = 11; $x }
sub in-for     { for 1..2 { my $x := 3 }; $x = 12; $x }
sub in-while   { my $i = 0; while $i++ < 2 { my $x := 3 }; $x = 13; $x }
sub in-given   { given 1 { my $x := 3 }; $x = 14; $x }
sub after-next { for 1..2 { my $x := 3; next }; $x = 15; $x }
sub in-try     { try { if 1 { my $x := 3; die } }; $x = 16; $x }
is in-if(), 10, 'an outer variable is writable after `if`';
is in-block(), 11, '... a bare block';
is in-for(), 12, '... `for`';
is in-while(), 13, '... `while`';
is in-given(), 14, '... `given`';
is after-next(), 15, '... a loop body left by `next`';
is in-try(), 16, '... an exception';
is $x, 16, '... and it is the outer one that was written';

our $package = 5;
if 1 { my $package := 3 }
$package = 6;
is $package, 6, 'an `our` variable too';

# A read-only outer one stays read-only.
sub param-if($p)    { if 1 { my $p = 3; $p = 7 }; $p = 4 }
sub param-block($p) { { my $p = 3; $p = 7 }; $p = 4 }
sub param-for($p)   { for 1..2 { my $p = 3; $p = 7 }; $p = 4 }
sub param-bind($p)  { for 1..2 { my $p := 3 }; $p = 4 }
dies-ok { param-if(1) }, 'a parameter is read-only again after `if`';
dies-ok { param-block(1) }, '... a bare block';
dies-ok { param-for(1) }, '... `for`';
dies-ok { param-bind(1) }, '... a loop that binds the name';

# The bound name itself is read-only for everything that sees it.
my &write-later;
my $later := 3;
&write-later = { $later = 9 };
dies-ok { write-later() }, 'a routine cannot write a bound name';
my &closure;
{ my $inner := 3; &closure = { $inner = 9 } }
dies-ok { closure() }, '... nor a closure that outlives the block';
my @closures;
for 1..2 { my $each := 3 + $_; @closures.push({ $each }) }
is @closures.map({ $_() }).join(' '), '4 5', 'closures keep the name of their iteration';
is do { my $y := 3; $y + 1 }, 4, 'a `do` block yields its value';
