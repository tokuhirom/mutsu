use Test;

# A closure created inside a program-scope sub shares the program scope's
# system names (package names, `$?FILE`, `$=pod`, imported names) through a
# layer instead of copying them on every creation (#7565). It must still see
# each of them exactly as before.

plan 8;

class Order { method hi { "mine" } }
my constant Less = 42;

sub mk-type { sub () { Order.^name ~ " " ~ Order.hi } }
is mk-type()(), "Order mine", "a program-scope class shadows the built-in enum of the same name";

sub mk-const { -> { Less } }
is mk-const()(), 42, "a program-scope constant shadows the built-in enum value";

sub mk-file { -> { $?FILE.IO.basename } }
is mk-file()(), "closure-in-sub-sees-program-scope-names.t", '$?FILE reads the program file';

sub mk-test { -> { &ok.name } }
is mk-test()(), "ok", "a name imported by `use` is visible";

sub mk-topic { -> { $_ } }
for <a> { is mk-topic()(), Any, 'the sub owns its own $_, not the loop topic' }

my $*dyn = 1;
sub mk-dyn { -> { $*dyn } }
my &dyn = mk-dyn();
$*dyn = 2;
is dyn(), 2, "a dynamic variable is looked up when the closure runs";

# Many creations in a loop, each called once (the #7565 loop shape).
sub rebound($n) { my &return = sub ($v) { $v + 1000 }; return $n }
my $sum = 0;
$sum += rebound(1) for ^100;
is $sum, 100100, "a closure created and called per iteration";

class Later { }
sub mk-later { -> { Later.^name } }
is mk-later()(), "Later", "a class declared after the sub is visible";
