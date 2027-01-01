use Test;

# `for X.list` in a method that ran often enough to be compiled: when X answers
# an array as one item (a deleted element, an element in parentheses, the
# answer of a method), the loop runs over its elements, not over the item (EEL's
# search index).
plan 10;

sub hot(&code) { code() for ^300; code() }

class Deleted {
    has %!e;
    method run(Int $id) {
        %!e{$id} = [1, 2];
        my $s = '';
        for (%!e{$id}:delete).list -> $p { $s ~= $p.raku ~ ',' }
        $s
    }
}
my $d = Deleted.new;
is hot({ $d.run(1) }), '1,2,', 'an element that :delete answers';

class Shapes {
    has @!a = [1, 2], [3];
    has %!h = a => [1, 2];
    method item-array { $[1, 2] }
    method item-list  { $(1, 2) }
    method empty      { $[] }
    method in-parens { my $s = ''; for (@!a[0]).list -> $p { $s ~= $p.raku ~ ',' }; $s }
    method or-else   { my $s = ''; for (%!h<a> // 3).list -> $p { $s ~= $p.raku ~ ',' }; $s }
    method array     { my $s = ''; for self.item-array.list -> $p { $s ~= $p.raku ~ ',' }; $s }
    method list-item { my $s = ''; for self.item-list.list -> $p { $s ~= $p.raku ~ ',' }; $s }
    method none      { my $s = ''; for self.empty.list -> $p { $s ~= $p.raku ~ ',' }; $s }
    method pairs-of  { my $s = ''; for self.item-array.list.kv -> $i, $p { $s ~= "$i=$p," }; $s }
    method itself    { my $s = ''; for self.item-array -> $p { $s ~= $p.raku ~ ',' }; $s }
    method bump      { for (@!a[0]).list -> $p is rw { $p++ }; @!a[0].raku }
    method grow      {
        my $n = 0;
        my @rows = [1, 2],;
        for (@rows[0]).list -> $p { @rows[0].push(5) if $n++ == 0 }
        $n
    }
}
my $o = Shapes.new;
is hot({ $o.in-parens }), '1,2,', 'an element in parentheses';
is hot({ $o.or-else }), '1,2,', 'an element with a fallback';
is hot({ $o.array }), '1,2,', 'an array that a method answers as an item';
is hot({ $o.list-item }), '1,2,', 'a list that a method answers as an item';
is hot({ $o.none }), '', 'an empty one';
is hot({ $o.pairs-of }), '0=1,1=2,', '.list.kv of one';
is hot({ $o.itself }), '$[1, 2],', 'without .list it is one item';
is hot({ $o.bump }), '$[302, 303]', 'the loop reaches the elements themselves';
is hot({ $o.grow }), 3, '... and sees one that is added meanwhile';
