use Test;

# An attribute bound to a value has no container: what its `is rw` accessor
# hands out cannot be assigned to (#25441).

plan 24;

class Box {
    has $.n is rw;
    method lit { $!n := 7; self }
    method raw(\v) { $!n := v; self }
    method param($v) { $!n := $v; self }
    method rw-param($v is rw) { $!n := $v; self }
    method copy($v is copy) { $!n := $v; self }
    method array { $!n := [1, 2]; self }
    method again { $!n := my $fresh = 1; self }
}

{
    my $o = Box.new.lit;
    throws-like { $o.n = 5 }, X::Assignment::RO, 'an assignment is refused';
    is $o.n, 7, 'and the value stays';
    dies-ok { $o.n++ }, '++ is refused';
    dies-ok { $o.n += 1 }, '+= is refused';
    dies-ok { $o.n .= succ }, '.= is refused';
    dies-ok { cas($o.n, 7, 8) }, 'cas is refused';
    dies-ok { my $r := $o.n; $r = 3 }, 'a store through a binding is refused';
    dies-ok { sub f($x is rw) { $x = 3 }; f($o.n) }, 'an `is rw` parameter is refused';
    is $o.n, 7, 'none of them changed it';
    is $o.n + 1, 8, 'it still reads';
}

{
    my $o = Box.new.raw(4);
    dies-ok { $o.n = 1 }, 'bound to a sigilless parameter that holds a value';
    my $x = 4;
    $o = Box.new.raw($x);
    $o.n = 1;
    is $x, 1, 'one that holds a variable is that variable';
}

{
    my $x = 4;
    my $o = Box.new.param($x);
    dies-ok { $o.n = 1 }, 'bound to a read-only parameter';
    is $o.n, 4, 'which keeps its value';
    $o = Box.new.rw-param($x);
    $o.n = 1;
    is $x, 1, 'bound to an `is rw` parameter it is writable';
    $o = Box.new.copy($x);
    $o.n = 9;
    is $o.n, 9, 'bound to an `is copy` parameter too';
}

{
    my class Built { has $.n is rw; submethod BUILD(:$n) { $!n := $n } }
    my $o = Built.new(n => 3);
    dies-ok { $o.n = 5 }, 'bound in BUILD';
    is $o.n, 3, 'the value stays';
}

{
    my class Method { has $.n; method lit { $!n := 7; self }; method ac is rw { $!n } }
    my $o = Method.new.lit;
    dies-ok { $o.ac = 5 }, 'an `is rw` method that ends in the attribute';
    is $o.n, 7, 'the value stays there too';
}

{
    my $o = Box.new.array;
    $o.n = 5;
    is-deeply $o.n, [5], 'an array it is bound to takes the assignment';
    $o = Box.new.lit.again;
    $o.n = 2;
    is $o.n, 2, 'bound to a variable afterwards it is writable';
    my $other = Box.new(n => 1);
    $other.n = 4;
    $other.n++;
    is $other.n, 5, 'another object of the class is not affected';
    try { Box.new.lit.n = 3 };
    is Box.new(n => 6).n, 6, 'nor a later one';
}
