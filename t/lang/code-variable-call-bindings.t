use Test;

# `&name(...)`: which binding answers whether an argument is passed by
# container, and what a closure called that way sees (#23853).

plan 30;

my @p = 3, 4;
{
    my &f = -> $x, $y { $x * $y };
    is &f(|@p), 12, 'a slip into a pointy block';
    is &f(|@p[0], 5), 15, 'a slip and a plain argument';
    is &f(2, |@p[1..1]), 8, 'a slip after a plain argument';
    dies-ok { &f(|@p, 1) }, 'too many items in the slip';
    dies-ok { &f(|()) }, 'too few';
    is-deeply @p, [3, 4], 'the array is unchanged';
}
{
    my @w = 1, 2;
    my &inc = -> $a is rw, $b { $a = $a + $b };
    &inc(|@w);
    is-deeply @w, [3, 2], 'a slip binds the element to an is rw parameter';
    sub through(&inc) { &inc(|@w) }
    through(-> $a, $b { $a + $b });
    is-deeply @w, [3, 2], 'a parameter of the same name answers for itself';
    through(-> $a is rw, $b { $a = $a * 10 });
    is-deeply @w, [30, 2], 'and takes the container when it wants one';
}
{
    my @w = 1, 2;
    sub inner(&cb) { &cb(|@w) }
    sub outer(&cb) { inner(-> $a, $b { $a - $b }) }
    is outer(-> $a is rw, $b { $a = 100 }), -1, 'the caller has a &cb of its own';
    is-deeply @w, [1, 2], 'which is not asked';
    sub inner2(&cb) { &cb(|@w) }
    sub outer2(&cb) { inner2(-> $a is rw, $b { $a = 7 }) }
    outer2(-> $a, $b { $a });
    is-deeply @w, [7, 2], 'nor when it takes values only';
}
{
    my @w = 1, 2;
    my &f = -> $a, $b { $a + $b };
    my @got;
    for ^3 {
        @got.push: &f(|@w);
        &f = -> $a is rw, $b { $a = $a + 10 } if $_ == 0;
    }
    is-deeply @got, [3, 11, 21], 'the variable changes between two calls of a site';
    is-deeply @w, [21, 2], 'and the container is passed from then on';
}
{
    my @w = 5, 6;
    sub make(&g) { -> $k { &g(|@w) + $k } }
    my &a = make(-> $x, $y { $x + $y });
    my &b = make(-> $x is rw, $y { $x = $x + 1 });
    is &a(1), 12, 'a captured code variable';
    is &a(2), 13, 'called again';
    is &b(1), 7, 'one that takes the container';
    is &b(1), 8, 'called again';
    is-deeply @w, [7, 6], 'the elements it wrote';
}
{
    my &f = -> $x { $x + 1 };
    is &f(any(1, 2)).gist, any(2, 3).gist, 'a Junction';
    is &f(|(1 | 2,)).gist, any(2, 3).gist, 'a Junction in a slip';
    my &n = -> $x, :$k = 0 { $x + $k };
    is &n(1, k => 4), 5, 'a named argument';
    is &n(|\(1, k => 5)), 6, 'a Capture with one';
    dies-ok { my $z = &f(|%(x => 1)) }, 'a Hash has no positional';
    my &w = * + 1;
    is &w(|[4]), 5, 'a WhateverCode';
    my &t = { $_ * 2 };
    is &t(|[4]), 8, 'a topic block';
    my $q = 4;
    my &m = { $_ = 9 };
    &m($q);
    is $q, 9, 'a block that writes its topic';
    my &s = sub ($x) { return $x + 2 };
    is &s(|[4]), 6, 'an anonymous sub';
}
{
    my &f = -> $x { die "bad $x" };
    is (try &f(1)) // $!.message, 'bad 1', 'an exception in the block';
    my &g = -> $x --> Int { $x };
    dies-ok { &g('a') }, 'the return type is checked';
}
