use Test;

plan 16;

# What a `temp` operand computes runs once, whatever is done to the operand.
class O { has $.x is rw = 1 }

{
    my @o = O.new(x => 1), O.new(x => 5), O.new(x => 7);
    my $i = 0;
    {
        (temp @o[$i++].x) *= 2;
        is @o».x, (2, 5, 7), '`(temp @o[$i++].x) *= 2` writes the object it saved';
        is $i, 1, 'and reads the subscript once';
    }
    is @o».x, (1, 5, 7), 'which is restored';
    $i = 0;
    {
        (temp @o[$i++].x) += 9;
        is @o».x, (10, 5, 7), '`+=`';
        is $i, 1, 'once';
    }
    is @o».x, (1, 5, 7), 'restored';
    $i = 0;
    {
        (temp @o[$i++].x) = 9;
        is (@o».x, $i), ((9, 5, 7), 1), '`=`';
    }
    is @o».x, (1, 5, 7), 'restored';
}
{
    my $n = 0;
    my $o = O.new;
    sub g { $n++; $o }
    {
        (temp g().x)++;
        is ($o.x, $n), (2, 1), 'the call before the accessor';
    }
    is $o.x, 1, 'restored';
    {
        temp g().x = 4;
        is ($o.x, $n), (4, 2), 'a plain `temp`';
    }
    is $o.x, 1, 'restored';
}
{
    my %h = a => 1, b => 2;
    my @k = <a b>;
    my $i = 0;
    {
        (temp %h{@k[$i++]})++;
        is-deeply %h, {a => 2, b => 2}, 'an element of a hash';
        is $i, 1, 'whose key is read once';
    }
    is-deeply %h, {a => 1, b => 2}, 'restored';
    my @a = 1, 2, 3;
    $i = 0;
    { (temp @a[$i++])++ }
    is (@a, $i), ([1, 2, 3], 1), 'an element of an array';
}
