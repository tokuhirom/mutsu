use Test;

# A statement-start named sub called on the spot may be followed by more
# expression or a statement modifier (#20493).

plan 7;

my @out;
sub a() { 42 }();
is a(), 42, 'a plain immediate call still declares the sub';

sub b() { 41 }() + 1 andthen @out.push: $_;
is @out[*-1], 42, 'an infix after the call';

sub c() { 'm' }().uc andthen @out.push: $_;
is @out[*-1], 'M', 'a method call after the call';

# Trait::Traced's shape; writing through the returned container is #20494.
my $r = sub d() { 'a' }() ~ 'b';
is $r, 'ab', 'a declaration as a term in an expression';

sub e($x) { @out.push: $x }(5) if True;
is @out[*-1], 5, 'a statement modifier after the call';

sub f($x) { @out.push: $x }(6) unless True;
isnt @out[*-1], 6, 'a false statement modifier skips the call';

is (b(), c(), d()).join(','), '41,m,a', 'every declaration is visible afterwards';
