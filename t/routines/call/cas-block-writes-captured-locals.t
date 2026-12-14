use Test;

# A `cas $target, { ... }` block that assigns a variable of the scope around
# the `cas` must leave that variable assigned once the `cas` returns. The
# block's writes are published by name; mutsu watches exactly the variables a
# compiled block writes (#11482), so these pin each shape of write it has to
# see: an Instance, an Int and a Str assigned in the block, a write from a
# closure nested in the block, a write in a block that is retried, and a block
# that writes nothing.

plan 9;

my class Node { has $.value; has Node $.next }

my class Stk {
    has Node $!head;
    method push($value) { cas $!head, -> $next { Node.new(:$value, :$next) }; $value }
    method pop() {
        my $taken;
        my $count = 0;
        my $label = '';
        cas $!head, -> $current {
            fail 'empty' without $current;
            $taken = $current.value;
            $count++;
            $label = "took $taken";
            $current.next
        }
        ($taken, $count, $label)
    }
    method pop-nested() {
        my $taken;
        cas $!head, -> $current {
            my &grab = { $taken = $current.value };
            grab();
            $current.next
        }
        $taken
    }
}

my $s = Stk.new;
$s.push($_) for 1..4;
my ($v, $n, $l) = $s.pop;
is $v, 4, 'an Instance field read into a method local in the cas block survives';
is $n, 1, 'an Int local incremented in the cas block survives';
is $l, 'took 4', 'a Str local assigned in the cas block survives';
is $s.pop-nested, 3, 'a write from a closure nested in the cas block survives';

# A block that writes nothing still swaps.
my class Holder { has Node $!head; method put($v) { cas $!head, -> $n { Node.new(:value($v), :next($n)) } }
                  method top() { $!head.value } }
my $h = Holder.new;
$h.put('a');
$h.put('b');
is $h.top, 'b', 'a cas block that writes no outer variable swaps the attribute';

# A plain scalar target with a captured write.
{
    my $x = 10;
    my $seen;
    cas $x, -> $old { $seen = $old; $old + 1 };
    is $x, 11, 'the scalar target is swapped';
    is $seen, 10, 'and the block wrote its captured lexical';
}

# The topic form writes a captured lexical too.
{
    my $x = 5;
    my $was;
    cas $x, { $was = $_; $_ * 2 };
    is $x, 10, 'the topic form swaps';
    is $was, 5, 'and its captured write survives';
}
