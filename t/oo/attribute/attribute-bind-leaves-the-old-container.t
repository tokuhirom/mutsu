use Test;

plan 10;

# `$!g := VALUE` gives the attribute another container. A Pair that was made of
# the attribute keeps the old one and its value.

{
    class Groups {
        has $!g;
        method step($x) { my $rv := Pair.new($x, $!g); $!g := [$x]; $rv }
    }
    my $g = Groups.new;
    my $a = $g.step(1);
    my $b = $g.step(2);
    $g.step(3);
    nok $a.value.defined, 'the first Pair keeps the unset value';
    is-deeply $b.value, [1], 'the second one the first Array';
}

{
    class Count {
        has $!g = 1;
        method step($x) { my $rv := Pair.new($x, $!g); $!g := $x; $rv }
        method now { $!g }
    }
    my $c = Count.new;
    my $a = $c.step(5);
    my $b = $c.step(6);
    is $a.value, 1, 'a Pair of the initial value';
    is $b.value, 5, 'a Pair of a bound value';
    is $c.now, 6, 'the attribute has the new one';
}

{
    class Shared {
        has $!g;
        method bind(\v) { $!g := v }
        method set($v) { $!g = $v }
    }
    my $s = Shared.new;
    my $x = 1;
    my $y = 2;
    $s.bind($x);
    $s.set(10);
    $s.bind($y);
    is $x, 10, 'a store goes to the bound variable, a later bind does not';
    $s.set(20);
    is $y, 20, 'and the next store goes to the next variable';
}

# A refused bind changes nothing.
{
    class Typed {
        has Int $.n is rw;
        method bind(\v) { $!n := v }
        method set($v) { $!n = $v }
    }
    my Int $i = 3;
    my $t = Typed.new;
    $t.bind($i);
    dies-ok { $t.bind("s") }, 'a value of another type is refused';
    $i = 11;
    is $t.n, 11, 'the attribute still has the variable it was bound to';
    $t.set(12);
    is $i, 12, 'and writes to it';
}
