use v6;
use Test;

# `import` of a module declared in the same file binds its exported arrays and
# hashes, not only its scalars.

plan 5;

module M {
    our @list is export = 1, 2;
    our %map  is export = a => 1;
    our $one  is export = 3;
    our sub grow { @list.push(3) }
}
import M;
is-deeply @list, [1, 2], 'an array';
is-deeply %map, {a => 1}, 'a hash';
is $one, 3, 'a scalar';
M::grow();
is-deeply @list, [1, 2, 3], 'the array is the one of the module';
@list.push(4);
is-deeply @M::list, [1, 2, 3, 4], 'both ways';
