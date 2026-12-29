use Test;

# Element stores, pop, shift, splice, reallocate and subbuf-rw edit a buffer's
# bytes in place: every alias sees them, and a buffer made from it does not.

plan 57;

{
    my $b = Buf.new(1, 2, 3);
    my $alias = $b;
    $b[1] = 300;
    is $b.list.join(','), '1,44,3', 'a store keeps the low bits';
    $b[5] = 9;
    is $alias.list.join(','), '1,44,3,0,0,9', 'a store past the end fills with zeros, seen by an alias';
    $b[0]++;
    ++$b[1];
    $b[2]--;
    $b[5] += 250;
    is $b.list.join(','), '2,45,2,0,0,3', 'steps and a compound store';
    $b[7]++;
    is $b.list.join(','), '2,45,2,0,0,3,0,1', 'a step past the end';
    is ($b[0, 9] = 5, 6).join(','), '5,6', 'what a slice store answers';
    is $b.elems, 10, 'a slice store grows';
    $b[2 .. 3] = 7, 8;
    is $b.list.join(','), '5,45,7,8,0,3,0,1,0,6', 'a range store';
    is $alias.elems, 10, 'the alias is the same buffer';
}

{
    my $b = Buf.new(1 .. 6);
    is $b.pop, 6, 'pop';
    is $b.shift, 1, 'shift';
    is $b.list.join(','), '2,3,4,5', 'after pop and shift';
    is $b.splice(1, 2).list.join(','), '3,4', 'splice answers the removed elements';
    is $b.list.join(','), '2,5', 'after splice';
    is $b.splice(1, 0, Buf.new(7, 8)).elems, 0, 'splice that removes nothing';
    is $b.list.join(','), '2,7,8,5', 'after inserting';
    is $b.splice(3, 1, Buf.new(1, 1, 1)).list.join(','), '5', 'splice at the end';
    is $b.list.join(','), '2,7,8,1,1,1', 'after that';
    is $b.splice(4).list.join(','), '1,1', 'splice to the end';
    is $b.splice(0, 2).list.join(','), '2,7', 'splice from the front';
    is $b.list.join(','), '8,1', 'after both';
    is $b.splice.list.join(','), '8,1', 'splice of everything';
    is $b.elems, 0, 'nothing is left';
    dies-ok { $b.pop }, 'pop of an empty buffer dies';
    dies-ok { $b.shift }, 'shift of an empty buffer dies';
    dies-ok { Buf.new(1, 2).splice(5) }, 'a splice outside the buffer dies';
    $b.push(4);
    is $b.list.join(','), '4', 'it can be filled again';
}

{
    my $b = Buf.new(1, 2, 3);
    $b.reallocate(5);
    is $b.list.join(','), '1,2,3,0,0', 'reallocate grows with zeros';
    $b.reallocate(2);
    is $b.list.join(','), '1,2', 'reallocate shrinks';
    $b.reallocate(3);
    is $b.list.join(','), '1,2,0', 'the dropped elements do not come back';
    $b.subbuf-rw(1, 1) = Buf.new(7, 8, 9);
    is $b.list.join(','), '1,7,8,9,0', 'subbuf-rw replaces a window';
    $b.subbuf-rw(3) = Buf.new(4);
    is $b.list.join(','), '1,7,8,4', 'subbuf-rw to the end';
}

{
    my $b = Buf.new(1, 2, 3);
    my $copy = Buf.new($b);
    my $blob = $b.Blob;
    my $sub = $b.subbuf(0, 2);
    $b[0] = 9;
    $b.pop;
    $b.shift;
    $b.splice(0, 1, Buf.new(5, 5));
    is $b.list.join(','), '5,5', 'the buffer';
    is $copy.list.join(','), '1,2,3', 'a copy keeps its bytes';
    is $blob.list.join(','), '1,2,3', 'its Blob keeps its bytes';
    is $sub.list.join(','), '1,2', 'a subbuf keeps its bytes';
}

{
    my $b = buf16.new(1, 2, 3);
    $b[1] = 70000;
    $b[4] = 65535;
    is $b.list.join(','), '1,4464,3,0,65535', 'a 16-bit store';
    is $b.pop, 65535, '16-bit pop';
    is $b.shift, 1, '16-bit shift';
    is $b.splice(1, 1, buf16.new(1000, 2000)).list.join(','), '3', '16-bit splice';
    is $b.list.join(','), '4464,1000,2000,0', 'after it';
    is $b.bytes, 8, 'its bytes';
}

{
    my $b = Buf[uint64].new(1);
    $b[1] = 18446744073709551615;
    is $b[1], 18446744073709551615, 'a full 64-bit element';
    my $s = Buf[int8].new(1);
    $s[1] = -2;
    is $s[1], -2, 'a signed element';
    is $s.pop, -2, 'popped';
}

{
    class C {
        has $.b = Buf.new(1, 2, 3);
        method edit { $!b[0] = 8; $!b.push(4); $!b.pop; $!b.shift; $!b[3] = 1; $!b }
    }
    my $o = C.new;
    is $o.edit.list.join(','), '2,3,0,1', 'an attribute';
    $o.b[0] = 6;
    is $o.b.list.join(','), '6,3,0,1', 'through its accessor';
    is $o.b.pop, 1, 'pop through it';
    is $o.b.elems, 3, 'removes the element';
    my @a = Buf.new(1, 2), Buf.new(3);
    @a[0][1] = 7;
    @a[1].push(4);
    @a[1].shift;
    is @a.map(*.list.join(',')).join('|'), '1,7|4', 'in an array';
    my $c = Buf.new(1, 2);
    my &f = { $c[0]++; $c.pop };
    is f(), 2, 'in a closure';
    is $c.list.join(','), '2', 'after the closure';
}

{
    my $b = Buf.new;
    $b[$_] = $_ +& 255 for ^3000;
    is $b.elems, 3000, 'filled by index';
    is $b[2999], 183, 'its last element';
    my $sum = 0;
    $sum += $b.pop while $b.elems;
    is $sum, (^3000).map(* +& 255).sum, 'emptied by pop';
    my $blob = Blob.new(1, 2);
    dies-ok { $blob[0] = 1 }, 'a Blob refuses a store';
    is $blob.list.join(','), '1,2', 'and is unchanged';
    dies-ok { $b<a> = 1 }, 'an associative store is refused';
}
