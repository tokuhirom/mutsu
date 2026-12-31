use Test;

# `$!x = @a` in a closure of a method stores into the attribute's container,
# which others may hold.

plan 11;

class O {
    has $.x is rw = 1;
    method held { 5, $!x }
    method container is rw { $!x }
    method store($v) { my $c = { $!x = $v; 1 }; $c() }
    method twice($v) { my $c = { $!x = $v; $!x = 3; 1 }; $c() }
    method through($v) { self.run({ $!x = $v }) }
    method run(&f) { f() }
}

for [1, 2], { a => 1 }, 7 -> $value {
    my $o = O.new;
    my $held = $o.held;
    $o.store($value);
    is-deeply $held[1], $value, "a list that holds the attribute sees {$value.raku}";
    is-deeply $o.x, $value, 'and so does the accessor';
}
{
    my $o = O.new;
    my $held = $o.held;
    $o.twice([1, 2]);
    is $held[1], 3, 'a second store';
    $o.x = 6;
    is $held[1], 6, 'a store from outside';
    $o.through([4]);
    is-deeply $held[1], [4], 'a closure another method runs';
}
{
    my $o = O.new;
    my $s := $o.container;
    $o.store([1, 2]);
    is-deeply $s, [1, 2], 'a bound container';
    $s = 6;
    is $o.x, 6, 'which is still that of the attribute';
}
