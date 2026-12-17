use v6;
use lib $?FILE.IO.parent(3).add('lib-role-param-closure-cell').Str;
use Test;
use RoleParamClosureCell;

# A closure in a role method that passes a role parameter to a call made the
# parameter a cell in the role's own package-lexical table, so the next
# parameterization's attribute default read the previous one's argument
# (Red's `.Bag` grouped by a stale projection alias, #22449).

plan 6;

class K { has $.n }

for ^3 -> $i {
    my $o = RoleParamClosureCell[K.new(:n(100)), K.new(:n($i))].new;
    $o.via-call;
    is $o.attr.n, $i, "attribute default of parameterization $i";
    is $o.param.n, $i, "role parameter read of parameterization $i";
}
