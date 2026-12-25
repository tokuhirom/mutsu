use Test;

# An object made while a class body runs has every attribute of the class,
# those declared further down included.

plan 14;

{
    my class C {
        my $one = C.new;
        has $.v = 5;
        method one { $one }
    }
    is C.one.v, 5, 'an attribute below the statement';
}
{
    my class C {
        our $one = C.new(v => 3);
        my @some = C.new(v => 1), C.new;
        my %by-name = a => ::?CLASS.new(v => 7);
        my ($p, $q) = $?CLASS.new(v => 8), C.new;
        has $.v = 5;
        has @.w = 1, 2;
        method one { $one }
        method some { @some }
        method named($k) { %by-name{$k} }
        method both { $p.v, $q.v }
    }
    is C.one.v, 3, 'given to new';
    is-deeply C.one.w, [1, 2], 'an array attribute';
    is-deeply C.some>>.v, [1, 5], 'in an array';
    is C.named('a').v, 7, 'made by ::?CLASS';
    is-deeply C.both, (8, 5), 'made by $?CLASS';
}
{
    my role R { has $.r = 2 }
    my class C {
        my $one = C.new;
        also does R;
        has $.v = 5;
        submethod BUILD { $!v = 9 }
        method one { $one }
    }
    is C.one.r, 2, 'an attribute of a role done below';
    is C.one.v, 9, 'set by BUILD';
}
{
    my class C { my $.one = C.new; has $.v = 5 }
    is C.one.v, 5, 'held in an attribute of the class';
}
{
    my class C {
        sub make { C.new }
        my $one = make;
        has $.v = 5;
        method one { $one }
    }
    is C.one.v, 5, 'made by a sub of the body';
}
{
    my class C {
        my $one = C.new;
        my class Inner { has $.z = 3 }
        constant K = 4;
        has Inner $.inner = Inner.new;
        has $.k = K;
        method one { $one }
    }
    is C.one.inner.z, 3, 'an attribute of a class declared in between';
    is C.one.k, 4, 'a default that names a constant';
}
{
    my class C {
        my $n = 0;
        my $one = C.new;
        has $.id = $n++;
        method one { $one }
    }
    is-deeply (C.one.id, C.new.id, C.new.id), (0, 1, 2), 'a counter of the body';
}
{
    my @order;
    my class C {
        @order.push: 'a';
        my $one = C.new;
        @order.push: 'b';
        has $.v = 5;
        @order.push: 'c';
    }
    is-deeply @order, ['a', 'b', 'c'], 'the statements keep their order';
}
