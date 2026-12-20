use Test;
plan 12;

# An enum value with a role mixed in (`b but R`) still answers as the enum
# value it wraps (#22877, PDF's t/indobj-name.t).
role R { }
enum E <a b>;
enum S « :x<X> »;

my $m = b but R;
sub takes-mu(Mu $v) { 'mu' }
sub takes-any(Any $v) { 'any' }
sub takes-e(E $v) { 'e' }
is takes-mu($m), 'mu', 'binds to a Mu parameter';
is takes-any($m), 'any', 'binds to an Any parameter';
is takes-e($m), 'e', 'binds to its enum type';
ok $m ~~ E, 'smartmatches its enum type';
ok $m ~~ R, 'smartmatches the mixed-in role';
ok $m.isa(Int), 'an Int-based enum value isa Int';
ok $m.isa(Mu), 'isa Mu';

my $s = x but R;
is takes-mu($s), 'mu', 'a Str-based one binds to Mu';
ok $s ~~ S, 'smartmatches its Str-based enum type';
ok x.isa(Str), 'a Str-based enum value isa Str';
nok x.isa(Int), 'and not Int';
ok a.isa(Cool), 'an enum value isa Cool';
