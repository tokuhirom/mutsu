use Test;

# A `<->` pointy block makes its parameter `is rw` on every control statement
# that takes one, so writing the parameter writes the tested container; an
# `else -> $y is rw` binds the condition's container too (#20643). Expected
# answers are rakudo 2026.11's.

plan 9;

{ my $x = 1; if $x -> $y is rw { $y = 5 }; is $x, 5, 'if -> $y is rw writes through' }
{ my $x = 1; if $x <-> $y { $y = 5 }; is $x, 5, 'if <-> writes through' }
{ my $x = 1; with $x <-> $y { $y = 7 }; is $x, 7, 'with <-> writes through' }
{ my $x = 1; with $x -> $y is rw { $y = 8 }; is $x, 8, 'with -> $y is rw writes through' }
{ my $x = 1; given $x <-> $y { $y = 3 }; is $x, 3, 'given <-> writes through' }
{
    my $i = 3;
    while $i <-> $j { $j--; last if $j < 1 }
    is $i, 0, 'while <-> writes through';
}
{ my $x = 0; if $x { } else -> $y is rw { $y = 9 }; is $x, 9, 'else -> $y is rw writes through' }
throws-like { if 0 { } else -> $y is rw { $y = 9 } }, X::Parameter::RW,
    'else -> $y is rw refuses a bare value';
{ my $x = 0; if $x { } else -> $z { is $z, 0, 'else -> $z still reads the condition' } }
