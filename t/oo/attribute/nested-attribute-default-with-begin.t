use Test;

# `has` in a block of a class whose default holds a `BEGIN`: the value is there
# at construction (#26062).

plan 5;

class B1 { constant k1 = 3 + 1; enum E1 (x1 => 2, y1 => (2 + 1)); do { has $.a = BEGIN { 4 } } }
BEGIN { 1 }
is B1.new.a, 4, 'beside computed declarations';

our $z2 = 3;
class B2 { constant k2 = $z2; do { has $.a = BEGIN { 4 } } }
BEGIN { 1 }
is B2.new.a, 4, 'beside a constant of a variable';

my $z3 = 3;
class B3 { BEGIN { $z3 }; enum E3 (x3 => 2, y3 => (2 + 1)); do { has $.a = BEGIN { 4 } } }
is B3.new.a, 4, 'beside another BEGIN';
is B3.new(a => 5).a, 5, 'a value given to .new wins';

class B4 { constant k4 = 3 + 1; enum E4 (x4 => 2, y4 => (2 + 1)); do { has $.a = (BEGIN { 4 }) + k4 } }
is B4.new.a, 8, 'in a larger expression';
