use Test;
use lib 't/lib';
use CallerUnitReader;

# `CALLER::UNIT::` is the outermost lexical scope of the caller's compilation
# unit (Data::Section::Simple reads its caller's `CALLER::UNIT::<$=finish>`).

plan 7;

my $unit-var = 'from the unit';
our $our-var = 'our';

is caller-finish(), "data\nlines\n", 'a module reads its caller unit\'s $=finish';
is caller-unit-var(), 'from the unit', 'and a lexical of the caller\'s unit';

sub reads-x { CALLER::UNIT::<$unit-var> }
is reads-x(), 'from the unit', 'a routine reads a unit lexical of its caller';

sub reads-our { CALLER::UNIT::<$our-var> }
is reads-our(), 'our', 'an our variable of the unit';

sub reads-finish { CALLER::UNIT::<$=finish> }
is reads-finish(), "data\nlines\n", '$=finish from the same unit';

sub outer-routine { my $only-here = 9; inner-routine() }
sub inner-routine { CALLER::UNIT::<$only-here> }
nok outer-routine().defined, 'a lexical of the calling routine is not in its unit scope';

sub own-local { my $mine = 1; CALLER::UNIT::<$mine> }
nok own-local().defined, 'nor is the reading routine\'s own lexical';

=finish
data
lines
