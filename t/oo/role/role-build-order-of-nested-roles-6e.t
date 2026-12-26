use v6.e.PREVIEW;
use Test;

# The BUILD of the roles that a role does: the last of them first, each after
# the roles it does itself, and each once.

plan 7;

my @ran;
role R0 { submethod BUILD { @ran.push('R0') } }
role R1 does R0 { submethod BUILD { @ran.push('R1') } }
role R2 does R0 { submethod BUILD { @ran.push('R2') } }
role R3 does R1 does R2 { submethod BUILD { @ran.push('R3') } }
class ByRole does R3 { submethod BUILD { @ran.push('C') } }
ByRole.new;
is @ran.join(' '), 'R0 R2 R1 R3 C', 'the roles of a role';

@ran = ();
class Direct does R1 does R2 { submethod BUILD { @ran.push('C') } }
Direct.new;
is @ran.join(' '), 'R0 R1 R2 C', 'the roles of a class keep their order';

@ran = ();
role T1 { submethod TWEAK { @ran.push('T1') } }
role T2 { submethod TWEAK { @ran.push('T2') } }
role T3 does T1 does T2 { submethod TWEAK { @ran.push('T3') } }
class Tweaked does T3 { submethod TWEAK { @ran.push('C') } }
Tweaked.new;
is @ran.join(' '), 'T2 T1 T3 C', 'TWEAK in the same order';

@ran = ();
role S1 does R0 { submethod BUILD { @ran.push('S1') } }
role S2 { submethod BUILD { @ran.push('S2') } }
role S3 does S1 does S2 { submethod BUILD { @ran.push('S3') } }
class Other does S3 { }
Other.new;
is @ran.join(' '), 'S2 R0 S1 S3', 'a role with roles of its own';

@ran = ();
class Twice does R0 does R1 { submethod BUILD { @ran.push('C') } }
Twice.new;
is @ran.join(' '), 'R0 R1 C', 'a role reached by two ways runs once';

@ran = ();
role A0 { submethod BUILD { @ran.push('A0') } }
role A1 { submethod BUILD { @ran.push('A1') } }
role A2 does A0 does A1 { submethod BUILD { @ran.push('A2') } }
class Merged does A0 does A2 { submethod BUILD { @ran.push('C') } }
Merged.new;
is @ran.join(' '), 'A1 A0 A2 C', 'the order is .^mro(:roles) turned round';

@ran = ();
role P0 { submethod TWEAK { @ran.push('P0') } }
role P1[::T] does P0 { submethod TWEAK { @ran.push('P1') } }
class Param does P1[Int] { submethod TWEAK { @ran.push('C') } }
Param.new;
is @ran.join(' '), 'P0 P1 C', 'a role with type parameters is no exception';
