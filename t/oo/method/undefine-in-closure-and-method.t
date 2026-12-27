use Test;

# `undefine` empties a captured array or hash and an attribute (#24928).

plan 6;

sub captured-array {
    my @m = 1, 2;
    my $alias = @m;
    my &clear = { undefine @m; 5 };
    clear();
    (@m.elems, $alias.elems)
}
is-deeply captured-array(), (0, 0), 'an array a closure captures, and its alias';

sub captured-hash {
    my %m = a => 1;
    my &clear = { undefine(%m); 5 };
    clear();
    %m.elems
}
is captured-hash(), 0, 'a hash a closure captures';

sub captured-map {
    my %m is Map = a => 1;
    my &clear = { undefine %m };
    try clear();
    ($!.defined, %m.elems)
}
is-deeply captured-map(), (True, 1), 'a captured Map refuses';

class A {
    has @.a;
    has %.h;
    method clear { undefine @!a; undefine %!h; self }
}
my $a = A.new(a => [1, 2], h => { b => 1 }).clear;
is-deeply $a.a, [], 'an array attribute';
is-deeply $a.h, {}, 'a hash attribute';

sub kept { state @m; undefine @m; @m.push(1); @m.elems }
kept();
is kept(), 1, 'a state array';
