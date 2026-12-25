use Test;

# `our @q := ...` binds the short name of its scope only, as `our $q := ...`
# does: neither an outer `our @q` nor the package's container changes (#23867).

plan 8;

our @q = 7, 8;
{
    our @q := (1, 2);
    is @q.raku, '(1, 2)', 'the array bound in the block';
    is { @q }().raku, '(1, 2)', 'and in a closure there';
}
is @q.raku, '[7, 8]', 'the outer array after the block';
is @OUR::q.raku, '[7, 8]', 'the array of the package';

our %h = a => 1;
{
    our %h := { b => 2 };
    is %h<b>, 2, 'the hash bound in the block';
}
is %h<a>, 1, 'the outer hash after the block';

{
    our @q = 3, 4;
    is @q.raku, '[3, 4]', 'an assignment in a block';
}
is @q.raku, '[3, 4]', 'stores into the array of the package';
