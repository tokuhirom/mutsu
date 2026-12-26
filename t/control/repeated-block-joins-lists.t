use Test;

# A block that zips captured lists, asks an expression for its container and
# passes a method call as an argument (#23291, #23292, #23293).

plan 17;

{
    my @digits = 3, 4, 5;
    my @signs = '+', '-';
    my @built = (@digits Z @signs).flat.Array.push(@digits.tail).join xx 3;
    is @built.join('|'), '3+4-5|3+4-5|3+4-5', 'a repeated chain over captured arrays';
    @digits.push(6);
    @signs.push('*');
    is ((@digits Z @signs).flat.Array.push(@digits.tail).join xx 2).join('|'),
        '3+4-5*6|3+4-5*6', 'the chain reads the arrays as they are now';
}

{
    my @a = 1, 2;
    my @grown = (@a.push(@a.elems).elems) xx 3;
    is @grown.join(','), '3,4,5', 'each repetition sees what the one before stored';
    is @a.join(','), '1,2,2,3,4', 'and the array keeps it';
}

{
    my @a = 1, 2;
    my &joined = { (@a Z @a).flat.Array.push(@a.tail) };
    my @first = joined();
    @first[4] = 9;
    is @a.join(','), '1,2', 'a pushed element is a copy, not the container';
    @a[1] = 7;
    is @first.join(','), '1,1,2,2,9', 'and does not follow the array';
}

{
    my @x = 1, 2;
    my @y = 3, 4;
    my &sums = { (@x Z+ @y).join(',') };
    my &pairs = { (@x Z=> @y).map({ .key ~ .value }).join(',') };
    my &crossed = { (@x X~ @y).join(',') };
    is sums() ~ '/' ~ sums(), '4,6/4,6', 'Z+ in a block';
    is pairs() ~ '/' ~ pairs(), '13,24/13,24', 'Z=> in a block';
    is crossed() ~ '/' ~ crossed(), '13,14,23,24/13,14,23,24', 'X~ in a block';
    @y = 10, 20;
    is sums(), '11,22', 'the block reads the new elements';
}

{
    sub infix:<Z>(|c) { 'mine' }
    my @x = 1, 2;
    my &b = { (@x Z @x).Str };
    is b(), 'mine', q{a user's infix:<Z> is called};
}

{
    my $o = class { has $.v is rw = 1; has @.l = 1, 2 }.new;
    my &f = { $o.l.push(3).elems };
    is f() ~ f(), '34', 'a push through an accessor reaches the attribute';
    sub bump($n is rw) { $n++ }
    my &g = { bump($o.v) };
    g() for ^3;
    is $o.v, 4, 'an accessor argument binds the attribute to an rw parameter';
}

{
    my @log;
    my $seq = (1, 2).map({ @log.push('ran'); $_ });
    is $seq.Array.push(3).join(','), '1,2,3', 'push onto the Array of a Seq';
    is @log.elems, 2, 'its block ran once per element';
    throws-like { $seq.Array.push(4) }, X::Seq::Consumed, 'the Seq is used up';
}

{
    my class Two does Iterable { method iterator { (8, 9).iterator } }
    my \x = (1, Two.new);
    is (x Z (3, 4)).flat.join(','), '1,3,8,9,4', 'flat reads an Iterable in a zipped row';
}
