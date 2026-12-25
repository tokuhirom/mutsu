use Test;

# A subset the program declares under a core type's name is the one a block's
# parameter checks, however often the block is called.
plan 3;

my subset UInt of Int where * > 5;
my &own = -> UInt:D $u { $u };

my $r;
$r = own(7) for ^300;
is $r, 7, 'a value of the subset binds';
dies-ok { own(3) }, 'a value only the core type admits does not';
dies-ok { own(-3) }, 'nor does one neither admits';
