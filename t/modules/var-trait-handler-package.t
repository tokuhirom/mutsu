use v6;
use Test;

# A variable trait handler runs as at compile time, where `$*PACKAGE` is the
# package the declaration is in (Trait::Traced's variable header reads
# `$*PACKAGE` as the declaring package).

plan 4;

my %seen;
multi trait_mod:<is>(Variable $v, :$pk!) { %seen{$v.name} = $*PACKAGE.^name }

my $top is pk = 1;
is %seen<$top>, 'GLOBAL', 'a top-level declaration sees GLOBAL';

sub id(\x) { x }
id(my $arg is pk);
is %seen<$arg>, 'GLOBAL', 'so does one inside an expression';

class Holder {
    method m { my $in is pk; }
}
Holder.m;
is %seen<$in>, 'Holder', 'a declaration in a method sees its class';

ok $*PACKAGE ~~ Failure, '$*PACKAGE is unset at run time outside a trait';
