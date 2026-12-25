use Test;

# Arithmetic on an instance of a subclass of Range answers an instance of the
# subclass (#23813).

plan 9;

class R is Range { has $.note is rw }
my $r = R.new(1, 3);
isa-ok $r + 1, R, 'Range + Real';
is-deeply ($r + 1).list, (2, 3, 4), 'with both ends moved';
isa-ok 1 + $r, R, 'Real + Range';
isa-ok $r - 1, R, 'Range - Real';
isa-ok $r * 2, R, 'Range * Real';
is-deeply ($r * 2).list, (2, 3, 4, 5, 6), 'with both ends multiplied';
isa-ok $r / 2, R, 'Range / Real';
is-deeply $r.list, (1, 2, 3), 'the operand stays as it was';
is ((1..3) + 1).^name, 'Range', 'a plain Range stays one';
