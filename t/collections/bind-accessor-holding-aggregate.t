use v6;
use Test;

# An `is rw` accessor of a `$` attribute hands out the attribute's Scalar also
# when it holds an Array or a Hash (#23584).

plan 17;

class Foo {
    has $.x is rw = [1, 2];
    method bump() { $!x[0] = 9; $!x.push(4); $!x }
}

{
    my $f = Foo.new;
    my $t := $f.x;
    is-deeply $f.bump, $[9, 2, 4], 'the methods still see the Array';
    $t[1] = 7;
    is-deeply $f.x, $[9, 7, 4], 'an element store through the bound variable';
    $t = 5;
    is $f.x, 5, 'an assignment replaces the Array';
}
{
    my $f = Foo.new(x => { a => 2 });
    my $t := $f.x;
    $t<b> = 3;
    is-deeply $f.x, ${ a => 2, b => 3 }, 'an element store into a Hash';
    $t = 5;
    is $f.x, 5, 'an assignment replaces the Hash';
}
{
    my $f = Foo.new;
    my $t := $f.x;
    my $g = $f.clone;
    $t = 3;
    is-deeply $g.x, $[1, 2], 'a clone keeps its own Scalar';
}
{
    sub set($p is rw) { $p = 4 }
    my $f = Foo.new;
    set($f.x);
    is $f.x, 4, 'an is rw parameter replaces the Array';
}
{
    my $f = Foo.new;
    $f.x .= Set;
    isa-ok $f.x, Set, '.= stores what the method returned';
    $f.x = [1, 2];
    $f.x += 3;
    is-deeply $f.x, 5, '+= stores the sum';
}
{
    class Bar { has @.x is rw }
    my $f = Bar.new(x => [1, 2]);
    $f.x .= map(* + 1);
    is-deeply $f.x, [2, 3], '.= map reads the Array before it is replaced';
    $f.x .= grep(* > 2);
    is-deeply $f.x, [3], '... and .= grep';
}
{
    my $o = Foo.new(x => 'a');
    {
        temp $o.x .= uc;
        temp $o.x x= 3;
        is $o.x, 'AAA', 'temp over .= and x=';
    }
    is $o.x, 'a', '... is restored';
}
{
    my $i = 1.5;
    my @a = 1, 2, 3;
    @a[$i]++;
    is-deeply @a, [1, 3, 3], '++ on an element with a Rat index';
    --@a[True];
    is-deeply @a, [1, 2, 3], '-- on an element with a Bool index';
    my $s = [1, 2, 3];
    $s[$i]--;
    is-deeply $s, $[1, 1, 3], '... of an Array in a Scalar';
    is @a[2.9]++, 3, 'the old value is returned';
}
