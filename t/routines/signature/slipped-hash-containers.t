use Test;

# https://github.com/tokuhirom/mutsu/issues/24902
# `f(|EXPR)` of a hash that is no `%` variable passes the containers of its
# values, as `f(|%h)` does.

plan 21;

sub cap(|c) { c<v> = 9; c<v> }
sub rw(:$v! is rw) { $v = 9; $v }
sub rest(*%o) { %o<v> = 9; %o<v> }

is cap(|%(:v(1))), 9, 'a hash contextualizer and |c';
is cap(|{ v => 1 }), 9, 'a hash composer and |c';
is rw(|{ v => 1 }), 9, 'a named `is rw` parameter';
is rest(|{ v => 1 }), 9, 'a slurpy hash';

class A { has %.h; method m(|c) { c<v> = 9; c<v> }; method own { cap(|%!h); %!h } }
is A.m(|{ v => 1 }), 9, 'a method with |c';

{
    my $a = A.new(h => { v => 1 });
    cap(|$a.h);
    is $a.h<v>, 9, 'the hash an accessor answers';
    is A.new(h => { v => 1 }).own<v>, 9, 'an attribute';
}

{
    my %h = q => { v => 1 };
    cap(|%h<q>);
    is %h<q><v>, 9, 'a hash in a hash, |c';
    %h<q><v> = 1;
    rw(|%h<q>);
    is %h<q><v>, 9, 'a hash in a hash, is rw';
    %h<q><v> = 1;
    rest(|%h<q>);
    is %h<q><v>, 9, 'a hash in a hash, slurpy';
}

{
    dies-ok { cap(|Map.new((v => 1))) }, 'the values of a Map are no containers';
    sub copy(:$v) { $v }
    is-deeply copy(|{ v => [1, 2] }), [1, 2], 'a plain parameter';
    sub raku(|c) { c.raku }
    is raku(|{ v => 1 }), '\(:v(1))', 'the .raku of the capture';
    sub pass(|c) { copy(|c) }
    is pass(|{ v => 1 }), 1, 'a capture passed on';
    multi kind(Int :$v!) { 'Int' }
    multi kind(Str :$v!) { 'Str' }
    is kind(|{ v => 1 }), 'Int', 'a multi with named parameters';
    is kind(|{ v => 'a' }), 'Str', '... and its other candidate';
    sub count(|c) { c.hash.elems }
    is count(|{}), 0, 'an empty hash';
}

{
    class B { method s(*%o) { %o<v> = 9 }; method n(:$v! is rw) { $v = 9 } }
    my %h = v => 1;
    B.s(|(%h,).head);
    is %h<v>, 9, 'a method with a slurpy hash';
    %h<v> = 1;
    B.n(|(%h,).head);
    is %h<v>, 9, 'a method with a named `is rw` parameter';
    %h<v> = 1;
    my &g = -> :$v is raw { $v = 9 };
    g(|(%h,).head);
    is %h<v>, 9, 'a closure with a named `is raw` parameter';
    my %*d = v => 1;
    cap(|%*d);
    is %*d<v>, 9, 'a dynamic hash';
}
