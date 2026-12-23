use Test;
use MONKEY-SEE-NO-EVAL;

# A dynamic variable an EVAL string declares ends with the EVAL, like its
# other lexicals (#23341).

plan 14;

my $*t = 42;
EVAL 'my $*t = 7; 1';
is $*t, 42, 'a twigil scalar keeps the outer value';
my @*l = 1;
EVAL 'my @*l = 7; 1';
is-deeply @*l, [1], 'an array';
my %*h = a => 1;
EVAL 'my %*h = b => 7; 1';
is-deeply %*h, {a => 1}, 'a hash';
my $d is dynamic = 42;
EVAL 'my $d is dynamic = 7; 1';
is $d, 42, 'a plain name declared dynamic';
EVAL 'my ($*t, $*w) = 1, 2; 1';
is $*t, 42, 'a list declaration';

EVAL 'my $*only = 7; 1';
is ($*only // 'none'), 'none', 'a name only the string declares is gone';
sub in-routine { EVAL 'my $*r = 7; 1'; $*r // 'none' }
is in-routine, 'none', 'in a routine too';
try EVAL 'my $*t = 6; die 1';
is $*t, 42, 'when the string dies';

EVAL '$*t = 43';
is $*t, 43, 'an assignment still reaches the outer variable';
sub reads { $*t }
is EVAL('my $*t = 7; reads()'), 7, 'code the string calls sees its variable';
is reads(), 43, 'and the outer one afterwards';
sub writes { EVAL 'my $*t = 7; 1'; $*t = 9 }
writes;
is $*t, 9, 'a routine still writes the variable of its caller';

{
    EVAL 'my $*OUT = class { method print(*@) { } }.new; print "lost"; 1';
    ok $*OUT ~~ IO::Handle, '$*OUT is the handle again';
}
is EVAL('{ my $*t = 5; $*t }()'), 5, 'a block of the string has its own';
