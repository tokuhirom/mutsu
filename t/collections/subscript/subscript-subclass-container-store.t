use Test;

# Only `$o<k> = v` calls ASSIGN-KEY. Every other write asks AT-KEY for the
# element, once, and writes the container that it answered (#24823).

plan 24;

my @log;
# The block ends with a value of its own, so that no element is its result.
sub calls(&code) { @log = (); code(); @log.join(' ') }

class H is Hash {
    method AT-KEY($k) is rw { @log.push("G$k"); callsame }
    method ASSIGN-KEY($k, $v) { @log.push("A$k"); callsame }
}
class A is Array {
    method AT-POS($i) is rw { @log.push("G$i"); callsame }
    method ASSIGN-POS($i, $v) { @log.push("A$i"); callsame }
}
class Holder { has $.h = H.new; has $.a = A.new }

my $h = H.new;
is calls({ $h<x> = 1; 0 }), 'Ax', 'a plain assignment calls ASSIGN-KEY';
is calls({ ($h<x>) = 2; 0 }), 'Gx', 'a parenthesized target asks AT-KEY';
is calls({ ($h<x>, my $y) = 3, 4; 0 }), 'Gx', 'so does an element of a list assignment';
is calls({ ($h<x y>) = 5, 6; 0 }), 'Gx Gy', 'and a parenthesized slice';
is calls({ $h<x> += 1; 0 }), 'Gx', '+= asks AT-KEY once';
is calls({ $h<x> ~= 'a'; 0 }), 'Gx', '~= asks AT-KEY once';
is calls({ $h<z> //= 1; 0 }), 'Gz', '//= on a missing element asks once';
is calls({ $h<z> //= 2; 0 }), 'Gz', '//= on a defined element asks once';
is $h.Hash.sort.map({ .key ~ .value }).join(' '), 'x6a y6 z1', 'the elements were written';

sub writer { $h<w> += 1; 5 }
is calls({ $h<v> += writer(); 0 }), 'Gv Gw', 'a right side that writes the hash';
is $h.Hash<v w>.join(' '), '5 1', 'each store wrote its own element';

sub down($n) { $h{$n} += down($n - 1) if $n; 1 }
is calls({ down(3); 0 }), 'G3 G2 G1', 'a recursive routine';
is $h.Hash<1 2 3>.join(' '), '1 1 1', 'wrote each level';

my $many = H.new;
@log = ();
$many<n> += 1 for ^500;
is +@log, 500, 'one call for each turn of a loop';
is $many.Hash<n>, 500, 'and the sum is right';

my $a = A.new;
is calls({ ($a[0]) = 1; 0 }), 'G0', 'a parenthesized array element';
is calls({ $a[0, 1] = 5, 6; 0 }), 'G0 G1', 'a slice of an array asks AT-POS for each element';
is calls({ $a[1] += 1; 0 }), 'G1', '+= on an array element';
is $a.List.join(' '), '5 7', 'the array was written';

my $o = Holder.new;
is calls({ ($o.h<x>) = 3; 0 }), 'Gx', 'an element of what a method answers';
is calls({ $o.h<x> += 3; 0 }), 'Gx', '+= on such an element';
is calls({ $o.a[0, 1] = 7, 8; 0 }), 'G0 G1', 'a slice of an array a method answers';
is $o.h.Hash<x> ~ $o.a.List.join(' '), '67 8', 'they were written';

{
    # The container a skipped `//=` read is not written by a later store.
    my $d = H.new;
    $d<x> = 1;
    $d<x> //= 2;
    $d<x>:delete;
    ($d<x>) = 9;
    is $d.Hash<x>, 9, 'a deleted element is created again';
}
