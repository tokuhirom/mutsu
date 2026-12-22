use Test;

plan 6;

# A role mixed into a container's `.VAR` is seen through every name bound to
# that container, not only the name it was applied through (#22983).
role R { method hi { 'hi' } }

my $x = 1;
$x.VAR does R;
ok $x.VAR ~~ R, 'the name the role was applied through';

my $y := $x;
ok $y.VAR ~~ R, 'an alias bound with :=';

sub g(\p) { p.VAR ~~ R }
ok g($x), 'a sigilless parameter bound to the variable';

my &c = { $x.VAR ~~ R };
ok c(), 'a closure over the variable';

is $y.VAR.hi, 'hi', 'the role method is callable through the alias';

my $z = 2;
my $w := $z;
nok $w.VAR ~~ R, 'another container is unaffected';
