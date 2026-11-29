use Test;

# `.key` / `.value` on a plain Pair held in a variable (a `for` topic, a
# `my $p`) answer from the built-in Pair row. Every shape the row serves must
# answer as the generic dispatch does, and every shape it must not serve
# (an override, an augment, a QuantHash weight pair) must still reach its own
# answer.

plan 12;

my %h = a => 1, b => [2, 3];
my @keys;
my @values;
for %h.list.sort(*.key) {
    @keys.push: .key.Str;
    @values.push: .value;
}
is-deeply @keys, ['a', 'b'], '.key on a hash pair topic';
is-deeply @values, [1, [2, 3]], '.value on a hash pair topic';

my $p = 'x' => 42;
is $p.key, 'x', '.key on a Pair variable';
is $p.value, 42, '.value on a Pair variable';

my $vp = (1 => 'one');
is-deeply $vp.key, 1, 'a data pair keeps its key object';

my %obj{Any} = 1 => 'a', 2.5 => 'b';
is-deeply %obj.list.map(*.key).sort.List, (1, 2.5), 'an object hash pair keeps its typed key';

my %live = n => 1;
for %live -> $e { %live<n> = 10; is $e.value, 10, '.value reads the live hash entry' }

my $bh = BagHash.new(<a a b>);
for $bh.pairs -> $w { $w.value = 5 if $w.key eq 'a' }
is $bh<a>, 5, 'a mutable Bag weight pair still writes through';

my $x = 1;
my $c = 'k' => $x;
$c.value = 7;
is $x, 7, '.value on a pair holding a container is that container';

{
    use MONKEY-TYPING;
    augment class Pair { method double() { self.value * 2 } }
    my $q = 'z' => 21;
    is $q.double, 42, 'an augmented Pair keeps its own .value';
}

class MyPair is Pair { method key() { 'mine' } }
my $mp = MyPair.new(key => 'k', value => 'v');
is $mp.key, 'mine', 'a Pair subclass override is honoured';

my $sum = 0;
for (^1000).map({ $_ => $_ * 2 }) { $sum += .value - .key }
is $sum, 499500, 'many pairs in a loop';
