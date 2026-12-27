use v6;
use Test;

# `:p`, `:kv`, `:k`, `:v` and `:delete` of `[ ]` on an object with its own
# `AT-POS` ask the object for the elements the subscript names (#24736).
plan 31;

class Plain {
    has @.asked;
    method AT-POS($i) { @!asked.push("at"); $i.raku }
    method EXISTS-POS($i) { @!asked.push("exists"); $i < 3 }
    method DELETE-POS($i) { "gone " ~ $i.raku }
}
my $p = Plain.new;

is-deeply $p[1]:p, (1 => '1'), ':p without `does Positional`';
is-deeply $p[1]:kv, (1, '1'), ':kv';
is-deeply $p[1]:k, 1, ':k';
is-deeply $p[1]:v, '1', ':v';
is-deeply $p[7]:p, (), ':p of a missing element';
is-deeply $p[7]:!p, (7 => '7'), ':!p of a missing element reads it';
is-deeply $p[0, 1]:kv, (0, '0', 1, '1'), ':kv of a slice';
is-deeply $p[1, 7]:p, (1 => '1',), 'a slice leaves a missing element out';

$p.asked = ();
$p[1]:v;
is $p.asked.join(' '), 'exists at', 'only the element named is asked for';

is-deeply $p[1.5]:p, (1.5 => '1'), 'the key is the index as written';
is-deeply $p[True]:p, ((True) => 'Bool::True'), 'a Bool reaches AT-POS as it is';
is-deeply $p["1"]:kv, ("1", '1'), 'a string';
is-deeply $p[1.5, True]:p, (1 => '1', (True) => 'Bool::True'), 'the keys of a slice';

is-deeply $p[1]:delete:p, (1 => 'gone 1'), ':delete:p answers what DELETE-POS did';
is-deeply $p[0, 1]:delete:kv, (0, 'gone 0', 1, 'gone 1'), ':delete:kv of a slice';
is $p[1.5]:delete, 'gone 1', 'DELETE-POS is handed an Int';
is $p["1"]:delete, 'gone 1', 'DELETE-POS and a string';
is-deeply ($p[True, 1.5]:delete).List, ('gone Bool::True', 'gone 1'), 'DELETE-POS and a slice';

class Keyed does Associative {
    method AT-KEY($k) { $k.raku }
    method EXISTS-KEY($k) { $k ne 'z' }
    method keys { <a b> }
}
my $k = Keyed.new;
is-deeply $k<z>:p, (), ':p of a missing key';
is-deeply $k<z>:!p, (z => '"z"'), ':!p of a missing key reads it';
is-deeply $k<a z>:!v, ('"a"', '"z"'), ':!v of a slice';

my @a = 1, 2, 3;
is-deeply @a[1.5, True]:p, (1 => 2, (True) => 2), 'a Bool in a slice of an Array stays the key';

class Cells {
    has @.cells = 1, 2, 3;
    method AT-POS($i) is raw { @!cells[$i] }
    method EXISTS-POS($i) { $i < 3 }
}
my $c = Cells.new;
($c[1]:p).value = 9;
is-deeply $c.cells, [1, 9, 3], ':p holds the container AT-POS handed out';
$_++ for $c[0, 1]:v;
is-deeply $c.cells, [2, 10, 3], 'so does :v of a slice';
is-deeply $p[$[0, 1]]:p, (2 => '2'), 'a list in an item is one index, its size';
ok ($p[0|7]:k) ~~ Junction, 'a Junction asks for each of its values';

class Removed does Associative {
    method AT-KEY($k) { "at $k" }
    method EXISTS-KEY($k) { True }
    method DELETE-KEY($k) { "gone $k" }
}
is-deeply Removed.new<a b>:delete:kv, ('a', 'gone a', 'b', 'gone b'), ':delete:kv of keys';

class Sized is Array { method AT-POS($i) { "x$i" } }
is-deeply Sized.new(1, 2, 3)[*], (1, 2, 3), '[*] of an `is Array` class is its list';
is Plain.new[**].elems, 1, '[**] of an object is the object';

{
    # A Whatever and a zen slice ask for the indices from 0 to `.end`.
    my class WithEnd {
        has $.end = 3;
        method AT-POS($i) { $i * 10 }
        method EXISTS-POS($i) { $i != 1 }
        method keys { (7, 8) }
    }
    is-deeply WithEnd.new[*]:k, (0, 2, 3), '[*]:k goes up to .end';
    is-deeply WithEnd.new[]:v, (0, 20, 30), '[]:v goes up to .end';
}
