# `my $t` keeps its container beside a sigilless `t`

Where a `my \t` or a parameter `\t` was in scope, `my $t = [1, 2]` stored the
array without the item container of a scalar variable, so `my @a = $t` flattened
it into two elements. The two names no longer mix
([#24385](https://github.com/tokuhirom/mutsu/issues/24385)).
