use Test;

# Assigning to a clone of an `@`/`%` that `does` a role keeps the role: the
# list assignment refills the container in place, roles included (#21619).

plan 8;

my role H { method hi { 'hi' } }

my @x; @x does H;
my @y := @x.clone;
@y = 1, 2;
is @y.^name, 'Array+{H}', 'an @ clone keeps the role after an assignment';
is @y.hi, 'hi', '... and its method';
is-deeply @y.List, (1, 2), '... and holds the values';

my %x; %x does H;
my %y := %x.clone;
%y = a => 1;
is %y.^name, 'Hash+{H}', 'a % clone keeps the role after an assignment';
is %y.hi, 'hi', '... and its method';

{
    my @z := @x.clone;
    @z = 3;
    is @z.^name, 'Array+{H}', 'in a nested scope too';
}

my @p; @p does H;
my @q := @p.clone;
@q = 4, 5;
@q = 6;
is @q.^name, 'Array+{H}', 'a second assignment keeps it as well';

my @plain = 1, 2;
@plain = @y;
is @plain.^name, 'Array', 'assigning from a role-carrying array does not copy its role';
