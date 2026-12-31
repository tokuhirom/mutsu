use Test;

# `f(($v))` passes the variable, as `f($v)` does: parentheses around a
# variable do not take its value.

my $v;
sub written(&call) { my @seen; for ^3 { $v = 5; call(); @seen.push: $v }; @seen.List }

sub plain(\h)      { h = 77 }
sub named(\h, :$n) { h = 77 }
sub dflt(\h, :$n = 4) { h = $n }
sub rw($h is rw, :$n)   { $h = 77 }
sub raw($h is raw, :$n) { $h = 77 }
my proto sub p(|) {*}
my multi sub p(\h, :$n) { h = 77 }
my multi sub p(Str \h, :$z!) { h = 78 }
my class C {
    method m(\h, :$n) { h = 77 }
    method r($h is rw) { $h = 77 }
}

is-deeply written({ plain(($v)) }),       (77, 77, 77), 'a term parameter';
is-deeply written({ named(($v)) }),       (77, 77, 77), 'beside an omitted named one';
is-deeply written({ named((($v))) }),     (77, 77, 77), 'two pairs of parentheses';
is-deeply written({ named(($v), :n) }),   (77, 77, 77), 'beside a passed named one';
is-deeply written({ named(($v), :n(1)) }), (77, 77, 77), 'with a value';
is-deeply written({ dflt(($v)) }),        (4, 4, 4),    'beside a default';
is-deeply written({ rw(($v)) }),          (77, 77, 77), 'is rw';
is-deeply written({ rw((($v)), :n) }),    (77, 77, 77), 'is rw beside a named one';
is-deeply written({ raw(($v)) }),         (77, 77, 77), 'is raw';
is-deeply written({ p(($v)) }),           (77, 77, 77), 'a multi';
is-deeply written({ p(($v), :n) }),       (77, 77, 77), 'a multi with a named argument';
is-deeply written({ C.m(($v)) }),         (77, 77, 77), 'a method';
is-deeply written({ C.m(($v), :n) }),     (77, 77, 77), 'a method with a named argument';
is-deeply written({ C.r(($v)) }),         (77, 77, 77), 'a method, is rw';
is-deeply written({ my $w := $v; named(($w)) }), (77, 77, 77), 'an alias';
is-deeply written({ my \t = $v; named((t)) }),   (77, 77, 77), 'a term';
is-deeply written({ my \t = $v; my &f = sub (\h, :$n) { h = 77 }; f((t)) }), (77, 77, 77), 'a term, to a code variable';
is-deeply written({ my \t = $v; EVAL 'named(t)' }), (77, 77, 77), 'a term, from EVAL';
is-deeply written({ EVAL 'named(($v), :n)' }), (77, 77, 77), 'from EVAL';
is-deeply written({ my &z = { named(($v)) }; z() }), (77, 77, 77), 'a captured variable';

{
    # a call of a sub that the calling block closes over
    my sub inner(\h, :$n) { h = 77 }
    is-deeply written({ inner(($v)) }), (77, 77, 77), 'a lexical sub';
    is-deeply written({ inner(($v), :n) }), (77, 77, 77), 'beside a named argument';
    is-deeply written({ my \t = $v; inner(t) }), (77, 77, 77), 'its term argument';
    is-deeply written({ my \t = $v; inner((t)) }), (77, 77, 77), 'in parentheses';
    is-deeply written({ my \t := 5; $v = (try { inner(t); 1 }) // 'dies' }), ('dies', 'dies', 'dies'), 'a term for a value';
    my constant K = 5;
    is-deeply written({ $v = (try { inner(K); 1 }) // 'dies' }), ('dies', 'dies', 'dies'), 'a constant';
}

sub changes(&body) {
    my @seen;
    for ^3 { $v = 5; my $*D = 5; @seen.push: body() }
    @seen.List
}
{
    my sub b(\h, :$n) { h++; h ~= 'x'; $_ ~= 'y' for h; my \g = h; g ~= 'z'; my $g := h; $g ~= '!'; h.VAR.^name ~ h }
    is-deeply changes({ b(($v)) ~ $v }), ('Scalar6xyz!6xyz!' xx 3).List, 'every way to write it';
    is-deeply changes({ named(($*D)); $*D }), (77, 77, 77), 'a dynamic variable';
    is-deeply changes({ state $s = 5; $s = 5; named(($s)); $s }), (77, 77, 77), 'a state variable';
}

# Aggregates and what an argument list makes of them.
{
    my @a = 1, 2, 3;
    my %h = a => 1;
    my $i = [1, 2];
    my $p = (a => 1);
    my sub n(*@a) { @a.elems }
    my sub n1(+@a) { @a.elems }
    my sub hh(\h, :$n) { h<b> = 1 }
    is n((@a)), 3, 'a slurpy flattens it';
    is n((@a), (@a)), 6, 'each of two';
    is n1((@a)), 3, 'the single argument';
    is n1(($i)), 1, 'an itemized one is one';
    is n(($i)), 1, 'for *@a too';
    is n((%h)), 1, 'a hash';
    hh((%h));
    is-deeply %h, { a => 1, b => 1 }, 'a hash is written';
    named((@a));
    is-deeply @a, [77], 'an array is assigned to';
    my sub two($x, $y) { "$x $y" }
    my $q = 1;
    is two(($q), 2), '1 2', 'a plain parameter';
    my @b; push @b, ($q); $q = 9;
    is-deeply @b, [1], 'push copies it';
    is-deeply [($q), ($q)], [9, 9], 'in a list';
    is (sub (|c) { c.elems ~ c.hash.elems })(($p)), '10', 'a pair in a variable stays positional';
    my &f = { $_ + 1 };
    is (1, 2).map((&f)).join(','), '2,3', 'a code variable';
}
dies-ok { rw((5)) }, 'a parenthesised literal is no variable';

done-testing;
