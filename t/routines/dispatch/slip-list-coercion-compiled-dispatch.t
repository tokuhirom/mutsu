use Test;

# The `.list`/`.Numeric` coercions the VM runs on its own dispatch through
# the compiled method resolver (#20195): `|$obj` through a user (inherited,
# multi) `list`, `+$range` through Range's Numeric, and
# Rakudo::Internals::JSON.to-json reading a Positional object's `list`.

plan 7;

class L { multi method list(L:D:) { (1, 2, 3) } }
class L2 is L { }
is (|L2.new).raku, 'slip(1, 2, 3)', '|$obj slips an inherited multi list';
is-deeply [|L2.new, 4], [1, 2, 3, 4], 'and the slip flattens into an array';

class R is Range { }
is-deeply (|R.new(1, 3)).List, (1, 2, 3), 'a Range subclass slips its inherited list';

is +(Inf..Inf), Inf, '+(Inf..Inf) is Inf';
is +(1..5), 5, '+(1..5) is the element count';

class P does Positional {
    has @.i = 1, 2;
    method list { @!i.List }
    method elems { 2 }
    method AT-POS($n) { @!i[$n] }
}
class P2 is P { }
is Rakudo::Internals::JSON.to-json(P2.new, :!pretty), '[1,2]',
    'to-json reads a Positional object through its inherited list';
is Rakudo::Internals::JSON.to-json([P.new, P2.new], :!pretty), '[[1,2],[1,2]]',
    'and through nested objects';
