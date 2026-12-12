use Test;

plan 8;

# A value-form BEGIN that ends with a scope variable hands out that
# variable's static container, which every call shares. `++`/`--` step
# through it, and the old value of an undefined one is 0, as for a
# variable operand (#20856). The values are rakudo's.

sub inc { my $x = 0; (BEGIN { $x })++ }
is inc(), 0, 'postfix ++ on the undefined static container answers 0';
is inc(), 1, 'the step is kept in the static container';

sub dec { my $y; (BEGIN { $y })-- }
is dec(), 0, 'postfix -- on the undefined static container answers 0';
is dec(), -1, 'and steps down';

sub pre { my $z; ++(BEGIN { $z }) }
is pre(), 1, 'prefix ++ answers the new value';
is pre(), 2, 'on the shared container';

sub f { my $x; my $c := BEGIN { $x }; $c = 3; $c.VAR.^name ~ ' ' ~ $c }
is f(), 'Scalar 3', 'the container binds and is writable at its site';
is f(), 'Scalar 3', 'on every call';
