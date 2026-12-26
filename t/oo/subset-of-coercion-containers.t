use v6;
use Test;

# A container whose element type is a subset of a coercion type stores the
# converted value, as one of the coercion type itself does (#24618).

plan 24;

subset C of Int();
subset S of Str();
subset Big of Int() where * > 3;
subset D of C;

{
    my C @a;
    @a[0] = "4";
    is-deeply @a[0], 4, 'an element store';
    @a.push("5");
    @a.unshift("3");
    @a.append("6", "7");
    is-deeply @a.List, (3, 4, 5, 6, 7), '.push, .unshift and .append';
    @a = "8", "9";
    is-deeply @a.List, (8, 9), 'a whole-array assignment';
    @a[0, 1] = "1", "2";
    is-deeply @a.List, (1, 2), 'a slice';
    my $e := @a[0];
    $e = "7";
    is-deeply @a[0], 7, 'a store through a bound element';
}
{
    my C @a = "6", "7";
    is-deeply @a.List, (6, 7), 'an initializer';
    my D @d = "6",;
    is-deeply @d[0], 6, 'a subset of that subset';
    my C @m[2;2] = ("1", "2"), ("3", "4");
    is-deeply @m[1;1], 4, 'a shaped array';
    is-deeply Array[C].new("4")[0], 4, 'Array[C].new';
}
{
    my C %h = a => "3";
    is-deeply %h<a>, 3, 'a hash initializer';
    %h<b> = "4";
    is-deeply %h<b>, 4, 'a hash store';
    %h.push: (c => "5");
    is-deeply %h<c>, 5, 'a hash .push';
    my %k{C};
    %k{"3"} = 1;
    is-deeply %k.keys.List, (3,), 'the key type of an object hash';
    my S %s;
    %s<a>++;
    is-deeply %s<a>, "1", 'an increment of a missing element';
}
{
    my class B {
        has C $.x = "1";
        has C $.y is rw;
        has C @.a;
        has C %.h;
        method set { $!x = "8"; self }
    }
    my $b = B.new(y => "3", a => ("4", "5"), h => { q => "6" });
    is-deeply $b.x, 1, 'the default of an attribute';
    is-deeply $b.y, 3, 'an argument of .new';
    is-deeply $b.a.List, (4, 5), 'an @ attribute';
    is-deeply $b.h<q>, 6, 'a % attribute';
    $b.y = "7";
    is-deeply $b.y, 7, 'a store through the accessor';
    is-deeply $b.set.x, 8, 'a store in a method';
    my class P { has C $.x; submethod BUILD(:$!x) {} }
    is-deeply P.new(x => "9").x, 9, 'an attributive parameter';
}
{
    my Big @a = "4";
    is-deeply @a[0], 4, 'a value the where clause takes';
    throws-like { @a[0] = "2" }, X::TypeCheck::Assignment, 'and one it refuses';
    is-deeply @a[0], 4, 'which is not stored';
}
