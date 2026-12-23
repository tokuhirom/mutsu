use Test;

# What a Buf takes as an element, and what it refuses (#23277).

plan 24;

is buf8.new([1, 2]).elems, 2, 'an Array';
is buf8.new(1..3).list, (1, 2, 3), 'a Range';
is buf8.new(buf8.new(1, 2)).list, (1, 2), 'a Buf';
is buf8.new(2 ** 64 - 1).list, (255,), 'a value wider than the element';
is buf64.new(2 ** 64 - 1).list, (18446744073709551615,), 'a full uint64';
is buf8.new(<1 2 3>).list, (1, 2, 3), 'IntStr elements';
is buf8.new(()).elems, 0, 'no elements';

dies-ok { buf8.new("a") }, 'a Str';
dies-ok { buf8.new(1, "a") }, 'a Str among others';
dies-ok { buf8.new(1.5) }, 'a Rat';
dies-ok { buf8.new((1, (2, 3))) }, 'a list in a list';
dies-ok { buf8.new(Int) }, 'a type object';
dies-ok { buf8.new((a => 1)) }, 'a Pair';
dies-ok { blob8.new("a") }, 'a Str in a Blob';
dies-ok { buf8.allocate(2, "a") }, 'a Str to allocate';

{
    my $b = buf8.new(1, 2);
    dies-ok { $b.push("a") }, 'push of a Str';
    dies-ok { $b.append("a") }, 'append of a Str';
    dies-ok { $b.unshift("a") }, 'unshift of a Str';
    dies-ok { $b.prepend("a") }, 'prepend of a Str';
    dies-ok { $b[0] = "a" }, 'a store of a Str';
    dies-ok { $b.splice(0, 1, "a") }, 'splice of a Str';
    $b.push(3);
    $b.append(4, 5);
    is $b[0], 1, 'the first element is as it was';
    is $b[*- 1], 5, 'append still adds';
}
is buf8.allocate(3, (1, 2)).list, (1, 2, 1), 'allocate repeats a pattern';
