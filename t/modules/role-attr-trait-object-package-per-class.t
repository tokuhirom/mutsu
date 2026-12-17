use v6;
use Test;
use lib $?FILE.IO.parent(2).add('lib-role-attr-package-custom-how').Str;
use RoleAttrPackageHOW;

# A role attribute whose trait mixed a role into its meta-object belongs to
# each class that composes the role. Reading the role's attributes while a
# second class composes it must not leave that class's copy naming the
# role's generic `$?CLASS` as its package (Red's t/012-roles, #22449).

plan 4;

role R { has $!id is col{:a} }

pmodel C does R { has $.x is col{:b} }
pmodel D does R { has $.x is col{:b} }

my %c = C.^attributes.map({ .name => .package.^name });
my %d = D.^attributes.map({ .name => .package.^name });

is %c<$!id>, 'C', 'the first class owns its copy of the role attribute';
is %d<$!id>, 'D', 'the second class owns its copy of the role attribute';
is %d<$!x>, 'D', 'the class body attribute belongs to the class';
is-deeply D.^attributes.first(*.name eq '$!id').args, {:a}, 'the copy keeps the trait mixin';
