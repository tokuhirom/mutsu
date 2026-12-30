use Test;

# An assignment through an accessor to an attribute that is bound (`:=`) to a
# container of its own: the store goes to that container.
plan 32;

class B {
    has $.x is rw;
    has $!keep;
    method bind-to($c is rw) { $!x := $c; self }
    method bind-value()      { $!x := 7; self }
    method unbind()          { $!x := my $fresh = 0; self }
}
sub store($o, $v) { $o.x = $v }

{
    my $v = 1;
    my $o = B.new.bind-to($v);
    for 1..4 { store($o, $_) }
    is $v, 4, 'the variable bound to has the last value';
    $o.x = 5;
    is $v, 5, 'also from a statement';
    $v = 6;
    is $o.x, 6, 'and the attribute sees the variable';
    $o.unbind;
    store($o, 8);
    is $v, 6, 'until it is bound to something else';
    is $o.x, 8, 'which takes the store';
}
{
    my Int $v = 1;
    my $o = B.new.bind-to($v);
    store($o, 2);
    is $v, 2, 'a typed variable';
    dies-ok { store($o, 'no') }, 'keeps its type';
    dies-ok { $o.x = 'no'; 1 }, 'also for a statement';
    is $v, 2, 'and its value';
    $o.x = Nil;
    is-deeply $v, Int, 'and takes Nil its way';
}
{
    my $v is default(42) = 1;
    my $o = B.new.bind-to($v);
    store($o, 2);
    $o.x = Nil;
    is $v, 42, 'and so does one with a default';
}
{
    my $o = B.new.bind-value;
    dies-ok { store($o, 1) }, 'a value takes no store';
    dies-ok { $o.x = 1; 1 }, 'nor from a statement';
    is $o.x, 7, 'and stays';
}
{
    my @a = 1, 2, 3;
    my %h = a => 1;
    my $o = B.new.bind-to(@a[1]);
    store($o, 'e');
    is-deeply @a, [1, 'e', 3], 'an array element';
    $o.bind-to(%h<a>);
    store($o, 'h');
    is %h<a>, 'h', 'a hash element';
    is-deeply @a, [1, 'e', 3], 'and the array is left alone';
}
{
    my $log = '';
    my $p := Proxy.new(FETCH => { 'got' }, STORE => -> $, $v { $log ~= $v });
    my $o = B.new.bind-to($p);
    $o.x = 'a'; $o.x = 'b';
    is $log, 'ab', 'a Proxy runs its STORE';
    is $o.x, 'got', 'and its FETCH';
}
{
    my $a = B.new(x => 1);
    my $b = B.new(x => 2);
    sub swap($p is rw, $q is rw) { ($p, $q) = ($q, $p) }
    swap($a.x, $b.x);
    is "$a.x() $b.x()", '2 1', 'accessors as is rw arguments';
    $a.x = 10; store($b, 20);
    is "$a.x() $b.x()", '10 20', 'and stores after it';
    $a.x = $b;
    ok $a.x === $b, 'an object is stored as itself';
}
{
    class W { has $!x; method bind-to($c is rw) { $!x := $c; self }; method x() is rw { $!x } }
    my Int $v = 1;
    my $o = W.new.bind-to($v);
    store($o, 2);
    is $v, 2, 'an accessor of the class itself stores in the variable';
    dies-ok { store($o, 'no') }, 'and keeps its type';
    is $v, 2, 'and its value';
}
{
    my Int @a = 1, 2;
    my $o = B.new.bind-to(@a[0]);
    store($o, 5);
    dies-ok { store($o, 'no') }, 'an element of a typed array';
    is-deeply @a.List, (5, 2), 'keeps its value';
}
{
    my subset Small of Int where * < 10;
    my Small $v = 1;
    my $o = B.new.bind-to($v);
    store($o, 9);
    dies-ok { store($o, 10) }, 'a subset';
    is $v, 9, 'is checked';
}
{
    my Array $v = [1];
    my $o = B.new.bind-to($v);
    store($o, [2, 3]);
    is-deeply $v, [2, 3], 'an array in a variable for arrays';
    dies-ok { store($o, 1) }, 'which takes nothing else';
    class T { has Int $.n is rw; method bind-to($c is rw) { $!n := $c; self } }
    my Int $i = 1;
    my $t = T.new.bind-to($i);
    $t.n = 4;
    is $i, 4, 'a typed attribute bound to a variable of the type';
}
