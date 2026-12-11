use Test;

# A `BEGIN` in a `package` or `module` body declared in a routine writes the
# unit's variable at BEGIN time, whether or not the routine ever runs, as one
# in a class body there does (#21019). So does one in a class or role nested
# in such a body. Its INIT and CHECK phasers run at their own time too.
# Checked against rakudo.

plan 7;

my $m;
sub fm { module M { BEGIN $m = 4 } }
is $m, 4, 'a module body in a routine';

my $p;
sub fp { package P { BEGIN $p = 5 } }
is $p, 5, 'a package body in a routine';

my $c;
sub fc { module MC { class N { BEGIN $c = 6 } } }
is $c, 6, 'a class in such a module body';

my $r;
sub fr { module MR { role N { BEGIN $r = 7 } } }
is $r, 7, 'a role in such a module body';

my @names;
sub fn { module MN { BEGIN @names.push: $?PACKAGE.^name } }
is-deeply @names, ['MN'], 'the BEGIN names its package';

my $ran;
sub fb { module MB { BEGIN $ran = 8; 1 } }
fb();
is $ran, 8, 'running the routine leaves the value';

my @order;
sub fi { module MI { INIT @order.push: 'init' } }
@order.push: 'main';
is-deeply @order, ['init', 'main'], 'an INIT in such a body runs before the mainline';
