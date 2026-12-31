use Test;

plan 24;

# A variable an `EVAL` declares is its own, whatever the case of its name.
my $E = 50; my $F = 50; my $G = 50; my $H = 50; my @Arr = 1, 2; my %Has = a => 1; my $low = 50;

EVAL 'my $E = 3; 1';
is $E, 50, 'the program keeps its variable';
is EVAL('$E'), 50, 'and a later EVAL reads it';

is EVAL('my $F = 3; sub a { $F }; a()'), 3, 'a sub of the EVAL reads the EVAL\'s';
is EVAL('sub b { $F }; b()'), 50, 'a sub of a later EVAL reads the program\'s';
is $F, 50, 'which is unchanged';

sub in-sub { EVAL 'my $G = 3; $G' }
is in-sub(), 3, 'an EVAL in a sub';
is $G, 50, '... leaves it';

{
    my $H = 7;
    EVAL 'my $H = 3; 1';
    is $H, 7, 'the variable of a block';
}
is $H, 50, '... and the one it shadows';

EVAL 'my @Arr = 3, 4, 5; 1';
is @Arr.elems, 2, 'an array';
EVAL 'my %Has; %Has<b c> = 1, 2; 1';
is %Has.keys.join, 'a', 'a hash';
EVAL 'my $low = 3; 1';
is $low, 50, 'a lowercase name';

EVAL 'my Int $E = 3; 1';
$E = 'text';
is $E, 'text', 'the type of the EVAL\'s variable ends with it';
$E = 50;

EVAL 'for 1 { my $E = 9 }; if 1 { my $E = 8 }; 1';
is $E, 50, 'declared in a block of the EVAL';
EVAL 'my ($E, $F) = 1, 2; 1';
is "$E $F", '50 50', 'a list declaration';

# An assignment writes through.
EVAL '$E = 77; 1';
is $E, 77, 'an assignment to the program\'s variable';
EVAL '{ my $E = 1; $E++ }; $E = 78; 1';
is $E, 78, '... beside a block with its own';

# New names end with the EVAL.
EVAL 'my $Fresh = 1; 1';
dies-ok { EVAL '$Fresh' }, 'a new name is unknown afterwards';

# Terms, constants and types of the same spelling.
class Kind { method what-kind { 'outer' } }
EVAL 'my $Kind = 5; 1';
is Kind.what-kind, 'outer', 'a class with the variable\'s name';
is EVAL('my $Kind = 5; Kind.what-kind ~ $Kind'), 'outer5', '... is still seen by the EVAL';
constant Term = 5;
EVAL 'my $Term = 6; 1';
is Term, 5, 'a constant with the variable\'s name';
is EVAL('my \Term = 7; Term'), 7, 'a term of the EVAL';
is Term, 5, '... leaves the constant';

# A closure of the EVAL keeps its variable.
my &kept = EVAL 'my $E = 5; -> { $E++ }';
kept();
is kept() ~ " $E", '6 78', 'a closure keeps the EVAL\'s variable';
