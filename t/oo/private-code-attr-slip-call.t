use Test;

plan 10;

class NF {
    has &.function;
    has $.value;
    has $!f;
    method call-slip(@args) { $!value = &!function(|@args) }
    method call-mixed($x, @rest) { &!function($x, |@rest) }
    method call-twice(@a, @b) { &!function(|@a, |@b) }
    method call-named(@a, %h) { &!function(|@a, |%h) }
}

my $o = NF.new(function => -> $x, $y { $x + $y });
is $o.call-slip([1, 2]), 3, '&!f(|@a) spreads the array';
is $o.value, 3, 'the result is stored';
is $o.call-slip((10, 20)), 30, '&!f(|@a) with a List';
is $o.call-mixed(4, [5]), 9, 'a plain argument before a slip';
is $o.call-twice([1], [2]), 3, 'two slips in one call';

my $n = NF.new(function => -> $x, :$scale = 1 { $x * $scale });
is $n.call-named([3], %(scale => 5)), 15, 'a slipped hash passes named arguments';
is $n.call-named([3], %()), 3, 'an empty slipped hash passes nothing';

my $c = NF.new(function => -> |c { c.elems });
is $c.call-slip([]), 0, 'an empty slip passes no arguments';
is $c.call-slip([1, 2, 3]), 3, 'a capture parameter sees each slipped item';

# A `&!f` call whose function returns a list.
my $l = NF.new(function => -> *@a { @a.reverse.join(',') });
is $l.call-slip([1, 2, 3]), '3,2,1', 'a slurpy callee receives the slipped items';
