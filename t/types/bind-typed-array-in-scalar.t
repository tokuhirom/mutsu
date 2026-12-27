use Test;

# `my @z := $x` binds the array that $x holds, whatever its declared type is.
plan 15;

{
    my $x = Array[Int].new(1, 2, 3);
    my @z := $x;
    @z[0] = 10;
    @z[1]++;
    @z[2] += 5;
    @z.push(4);
    is-deeply $x.List, (10, 3, 8, 4), 'writes to the bound name reach an Array[Int] in a scalar';
    ok @z.WHICH eq $x.WHICH, 'the bound name is the same object';
    $x[0] = 7;
    is @z[0], 7, 'and the other way round';
    is @z.^name, 'Array[Int]', 'its type is kept';
    dies-ok { @z[0] = 'a' }, 'the element type is still checked';
    is @z[0], 7, 'a refused store changes nothing';
}

{
    my $s = Array[Str].new('a');
    my @z := $s;
    @z.push('b');
    is $s.join(','), 'a,b', 'push reaches an Array[Str]';
    my @other = 1, 2;
    @z := @other;
    @z.push(3);
    is @other.elems, 3, 'the name can be bound again';
    is $s.elems, 2, 'which leaves the first array alone';
}

{
    my $h = Hash[Int].new;
    my %z := $h;
    %z<a> = 1;
    %z<b>++;
    is-deeply $h.sort.map({ .key => .value }).List, (a => 1, b => 1), 'a Hash[Int] in a scalar is bound too';
}

{
    class M is Array { method total { self.sum } }
    my $m = M.new(1, 2, 3);
    my @z := $m;
    @z[0] = 5;
    @z.push(4);
    is $m.total, 14, 'writes reach an object of a class that is Array';
    is @z.^name, 'M', 'the bound name keeps the class';
    is @z.total, 14, 'and its methods';
    @z[1]++;
    is $m[1], 3, 'an increment reaches it';
    ok @z.WHICH eq $m.WHICH, 'it is the same object';
}
