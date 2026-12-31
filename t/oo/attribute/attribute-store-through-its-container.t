use Test;

# An attribute whose container was handed out once keeps it: a store into the
# attribute goes through it, and everything that got the container sees it.

plan 34;

class C {
    has $.w is rw = 1;
    has Int $.v = 2;
    has $.u is default(7) = 3;
    has Real $.r = 1.5;
    method list { ($!w, $!v, $!u, $!r) }
    method set-w($x) { $!w = $x }
    method set-v($x) { $!v = $x }
    method set-u($x) { $!u = $x }
    method set-r($x) { $!r = $x }
    method both($x, $y) { $!w = $x; $!v = $y; $!w }
    method step { $!w++; $!w += 2; $!w max= 3; $!w }
    method twice($x) { $!w = $x; $!w = $!w + 1; self.w }
    method bind-w(\y) { $!w := y }
    method bind-v(\y) { $!v := y }
}

{
    my $o = C.new;
    my $l = $o.list;
    my ($wrong, $last) = 0, 0;
    for ^400 { $o.set-w($_); $wrong++ unless $o.w == $_ && $l[0] == $_ }
    is $wrong, 0, 'a store shows in the list that holds the container';
    for ^400 { $o.set-v($_); $wrong++ unless $o.v == $_ && $l[1] == $_ }
    is $wrong, 0, 'with a type';
    for ^400 { $o.set-r($_ + 0.5); $wrong++ unless $o.r == $_ + 0.5 && $l[3] == $_ + 0.5 }
    is $wrong, 0, 'with a type that is not a core one';
    for ^400 { $wrong++ unless $o.both($_, $_ + 1) == $_ && $l[0] == $_ && $l[1] == $_ + 1 }
    is $wrong, 0, 'two stores';
    for ^400 { $o.set-w($_); $wrong++ unless $o.step == max($_ + 3, 3) && $l[0] == $o.w }
    is $wrong, 0, 'a step';
    for ^400 { $wrong++ unless $o.twice($_) == $_ + 1 && $l[0] == $_ + 1 }
    is $wrong, 0, 'a store read back through the accessor';
    $l[0] = 'x';
    is $o.w, 'x', 'and a store into the list shows in the attribute';
    for ^400 { $o.set-w('s' ~ $_) }
    is $l[0], 's399', 'strings';
}

{
    my $o = C.new;
    my $l = $o.list;
    $o.set-v(5) for ^400;
    my $died = 0;
    for ^400 { try $o.set-v('a'); $died++ if $! ~~ X::TypeCheck }
    is $died, 400, 'the type of the attribute is checked';
    is $l[1], 5, 'and the value stays';
    $died = 0;
    for ^400 { try $o.both(8, 'b'); $died++ if $! ~~ X::TypeCheck }
    is $died, 400, 'also when it is the second store';
    is $o.w, 8, 'after the first';
    $o.set-v(Nil) for ^400;
    ok $l[1] === Int, 'Nil resets it to the type';
    $o.set-u($_) for ^400;
    is $l[2], 399, 'an attribute with a default';
    $o.set-u(Nil) for ^400;
    is $l[2], 7, 'and Nil gives the default';
}

{
    my $o = C.new;
    my Int $y = 1;
    $o.bind-w($y);
    $o.set-w($_) for ^400;
    is $y, 399, 'an attribute bound to a variable';
    my $died = 0;
    for ^400 { try $o.set-w('a'); $died++ if $! ~~ X::TypeCheck }
    is $died, 400, 'whose type is checked';
    is $y, 399, 'and keeps its value';

    subset Big of Int where * > 10;
    my Big $b = 11;
    $o.bind-w($b);
    $o.set-w(20) for ^400;
    is $b, 20, 'a variable with a subset';
    $died = 0;
    for ^400 { try $o.set-w(3); $died++ if $! ~~ X::TypeCheck }
    is $died, 400, 'which is checked';
    is $b, 20, 'too';

    my $d is default(9) = 1;
    $o.bind-w($d);
    $o.set-w(4) for ^400;
    is $d, 4, 'a variable with a default';
    $o.set-w(Nil) for ^400;
    is $d, 9, 'which Nil gives';

    my Real $r = 1;
    $o.bind-v($r);
    $o.set-v(6) for ^400;
    is $r, 6, 'a variable with a wider type';

    $o.bind-w(5);
    $died = 0;
    for ^400 { try $o.set-w(3); $died++ if $! }
    is $died, 400, 'a value has no container to store into';
    is $o.w, 5, 'and stays';
}

{
    my @src = 1, 2;
    my $o = C.new;
    $o.w = @src;
    $o.set-w(3) for ^400;
    is-deeply @src, [1, 2], 'an array assigned to the attribute is left alone';
    is $o.w, 3, 'and the attribute gets the value';
}

{
    my $o = C.new;
    my $l = $o.list;
    my $copy = $o.clone;
    $copy.set-w($_) for ^400;
    is $o.w, 1, 'a clone has a container of its own';
    is $copy.w, 399, 'which is stored into';
}

{
    my $o = C.new;
    my $alias := $o.w;
    $o.set-w($_) for ^400;
    is $alias, 399, 'a variable bound to the `is rw` accessor';
    $alias = 'z';
    $o.set-w($o.w ~ 'y');
    is $alias, 'zy', 'both ways';
}

{
    my $o = C.new;
    my $l = $o.list;
    await (^4).map: { start { $o.set-v($_) for ^500 } };
    is $o.v, 499, 'stores of several threads';
    is $l[1], 499, 'into one container';
}
