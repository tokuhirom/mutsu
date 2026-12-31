use Test;

plan 60;

# An entry of a slurpy `*%h` is the argument itself: one that is in no
# container cannot be assigned, one that is a variable writes that variable.

sub store(*%h)  { %h<k> = 9; %h<k> }
sub incr(*%h)   { %h<k>++; %h<k> }
sub each(*%h)   { $_ = 9 for %h.values; %h<k> }
sub bound(*%h)  { my $x := %h<k>; $x = 9; %h<k> }
sub inner(*%h)  { sub g { %h<k> = 9 }; g; %h<k> }
sub fresh(*%h)  { %h<z> = 2; %h<k>:delete; %h<k> = 4; %h<k> }
class C {
    method store(*%h) { %h<k> = 9; %h<k> }
    method under      { %_<k> = 9; %_<k> }
}

my \t = 4;
dies-ok { store(k => t) },     'a term: assignment';
dies-ok { incr(k => t) },      'a term: ++';
dies-ok { each(k => t) },      'a term: the topic of .values';
dies-ok { bound(k => t) },     'a term: a bound variable';
dies-ok { inner(k => t) },     'a term: a sub in the body';
dies-ok { C.store(k => t) },   'a term: a method';
dies-ok { C.under(k => t) },   'a term: the implicit %_';
is fresh(k => t), 4,           'a deleted entry can be made again';
is t, 4,                       'the term keeps its value';

my $list = (1, 2);
dies-ok { store(k => 5) },           'a literal';
dies-ok { store(k => $list[0]) },    'an item of a List';
dies-ok { store(k => 4 + 1) },       'the value of an expression';
dies-ok { C.under(k => $list[0]) },  'an item of a List, the implicit %_';
is $list.join(','), '1,2', 'the List is not changed';

my &pointy = -> $q { store(k => $q) };
my &anon   = sub ($q) { my $r = store(k => $q); $r };
dies-ok { pointy(3) }, 'a parameter of a pointy block, as its last statement';
dies-ok { anon(3) },   'a parameter of an anonymous sub';
sub named($q) { C.store(k => $q) }
dies-ok { named(3) } for ^3;
{
    sub raw(:$k is raw) { $k = 9 }
    sub cap(|c) { c<k> = 9; c<k> }
    my &r = -> $q { raw(k => $q) };
    my &c = -> $q { cap(k => $q) };
    dies-ok { r(3) }, 'a parameter handed to `is raw`';
    dies-ok { c(3) }, 'a parameter handed to a capture';
    dies-ok { cap(k => t) }, 'a term handed to a capture';
}

# What has a container keeps it.
my $x = 4;
is store(k => $x), 9, 'a variable';
is $x, 9, 'is written';
my \alias := $x;
store(k => (alias));
$x = 4; store(k => alias);
is $x, 9, 'a term bound to a variable writes that variable';
my @a = 1, 2;
store(k => @a[0]);
is @a.join(','), '9,2', 'an element';
@a = 1, 2;
store(k => @a.AT-POS(1));
is @a.join(','), '1,9', 'an element AT-POS answers';
store(k => %*ENV<MUTSU_T_NONE>);
is %*ENV<MUTSU_T_NONE>, 9, 'an entry of %*ENV';
%*ENV<MUTSU_T_NONE>:delete;
my $env := %*ENV<MUTSU_T_BOUND>;
$env = 6;
is %*ENV<MUTSU_T_BOUND>, 6, 'a variable bound to an entry of %*ENV';
%*ENV<MUTSU_T_BOUND>:delete;
my $buf = Buf.new(1, 2);
is store(k => $buf[0]), 9, 'an element of a Buf can be written';
is C.store(k => $buf[0]), 9, 'an element of a Buf, in a method';
my &rw = -> $q is rw { store(k => $q) };
my $n = 1; rw($n);
is $n, 9, 'an `is rw` parameter writes on';
@a = 1, 2;
store(k => $_) for @a;
is @a.join(','), '9,9', 'the topic of a loop over an Array';

# The items of a List that an accessor answers.
class P { has $.l = (1, 2) }
my $p = P.new;
dies-ok { $p.l[0] = 9 }, 'an item of a List an accessor answers';
is $p.l.join(','), '1,2', 'is not stored';
my $pair = k => (1, 2);
dies-ok { $pair.value[0] = 9 }, 'an item of the List that is the value of a Pair';
is $pair.value.join(','), '1,2', 'is not stored either';

# The elements of a hash that is no variable are containers too.
{
    sub opts { %(k => 1) }
    my %deep = a => { k => 1 };
    is C.under(|opts()), 9, 'the result of a call';
    is C.under(|{ k => 1 }), 9, 'a hash literal';
    is C.under(|%deep<a>), 9, 'an element that is a hash';
    is %deep<a><k>, 9, 'is written';
    is store(|opts()), 9, 'the result of a call, in a sub';
    my class Own { has %.o = k => 1; method go { C.under(|%!o) } }
    my $own = Own.new;
    is $own.go, 9, 'an attribute';
    is $own.o<k>, 9, 'is written too';
}

# A method that hands its arguments on keeps the containers.
{
    my class Base {
        method implicit      { %_<k>++; %_<k> }
        method explicit(*%h) { %h<k>++; %h<k> }
        method with          { %_<k>++; %_<k> }
        method next          { %_<k>++; %_<k> }
    }
    my class Sub is Base {
        method implicit      { callsame }
        method explicit(*%h) { nextsame }
        method with(*%h)     { callwith(|%h) }
        method next          { nextwith(|%_) }
    }
    for <implicit explicit with next> -> $m {
        my %fw = k => 5;
        Sub."$m"(|%fw) for ^3;
        is %fw<k>, 8, "an element, through .$m";
        my $v = 3;
        Sub."$m"(:k($v)) for ^3;
        is $v, 6, "a variable, through .$m";
    }
    dies-ok { Sub.implicit(:k(3)) }, 'a value has no container behind `callsame`';
    dies-ok { Sub.next(:k(3)) }, 'nor behind `nextwith`';
}

# An element that does not exist yet is made by the first store.
{
    my %g; my @a;
    sub mapped(*%h) { %h.map({ .value = 9 }).eager }
    mapped(k => %g<a>);
    is %g<a>, 9, 'through the Pairs of `.map`';
    mapped(k => @a[1]);
    is @a[1], 9, 'of an array';
    sub pairs(*%h) { .value = 8 for %h.pairs }
    pairs(k => %g<b>);
    is %g<b>, 8, 'through `.pairs`';
    sub after(*%h) { %h<k> = 1; .value = 3 for %h; %h<k> }
    is after(k => %g<c>), 3, 'after a store by key';
    is %g<c>, 3, 'which wrote the same element';
    sub looked(*%h) { %h.raku; %h.pairs.elems }
    looked(k => %g<d>);
    nok %g<d>:exists, 'a read makes none';
}
