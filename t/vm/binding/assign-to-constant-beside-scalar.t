use Test;

# `yy = 5` in a sub means the constant, never a `$yy` around it (#24333).

plan 11;

constant yy = 3;
my $yy = 1;

sub assign { yy = 5; 1 }
throws-like { assign() }, X::Assignment::RO, 'a constant refuses the assignment in a sub';
is $yy, 1, '... and the scalar of its name keeps its value';
is yy, 3, '... as the constant does';

class InMethod { method assign { yy = 5 } }
dies-ok { InMethod.assign }, 'the same in a method';
is $yy, 1, '... leaves the scalar alone';

enum Colour <red green>;
my $red = 1;
sub assign-enum { red = 5 }
dies-ok { assign-enum() }, 'an enum value refuses the assignment in a sub';
is $red, 1, '... and the scalar of its name keeps its value';

my \zz = my $ = 3;
my $zz = 1;
sub assign-term { zz = 5 }
assign-term();
is zz, 5, 'a sigilless variable takes the assignment in a sub';
is $zz, 1, '... and the scalar of its name does not';

sub with-parameter(\qq) { my $qq = 1; sub inner { qq = 5 }; inner(); $qq }
my $given = 2;
is with-parameter($given), 1, 'the same for a sigilless parameter';
is $given, 5, '... which writes the argument';
