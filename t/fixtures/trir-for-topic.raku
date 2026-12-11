use nqp;

# Fixture for t/vm/codegen/adr20992-trir-for-topic.t: a TRIR routine runs
# `for EXPR { ... }` with the implicit topic (ADR-20992 B.2), the shape of
# JSON::Fast's `pretty-*` / `unpretty-*` helpers. Every routine is called at
# least twice.

# A list walker over the enclosing activation's `str` array: a `List`, an
# `Array`, a `Hash`'s pairs, a `Range`, a lazy `.map` (whose callback and
# the body interleave), a gather, an empty list and an itemized value.
my @log;
sub render(\x) {
    my str @out;
    # Logs each element, so a lazy source's interleaving with the loop
    # body shows.
    sub one(\v --> Nil) { @log.push("b{v}"); nqp::push_s(@out, ~v) }
    sub walk(\positional --> Nil) {
        nqp::push_s(@out, '[');
        for positional.list {
            one($_);
            nqp::push_s(@out, ',');
        }
        nqp::push_s(@out, ']');
    }
    sub pairs(\associative --> Nil) {
        for associative.sort {
            nqp::push_s(@out, .key.Str);
            nqp::push_s(@out, '=');
            one(.value);
            nqp::push_s(@out, ';');
        }
    }
    sub nested(\rows --> Nil) {
        for rows.list {
            walk($_);
        }
    }
    sub once(\item --> Nil) {
        for item {
            nqp::push_s(@out, '<');
            one($_);
            nqp::push_s(@out, '>');
        }
    }
    walk(x);
    pairs(%(a => 1, b => 2));
    walk((1, 2).List);
    walk(1..3);
    walk((1..3).map({ @log.push("m$_"); $_ * 2 }));
    walk(gather { for 1..2 { @log.push("g$_"); take $_ } });
    walk(());
    nested([[1, 2], [3]]);
    once($(7, 8));
    nqp::join('', @out)
}

# The topic aliases an `Array`'s element: a callee that binds it sigilless
# writes the element. A `List`'s element is immutable, as on the untyped path.
sub bump(\o --> Nil) { o = o * 10 }
sub bump-all(\p --> Nil) {
    for p.list {
        bump($_);
    }
}

for ^2 {
    @log = ();
    say 'render => ', render([4, 5]);
    say 'log => ', @log.join(',');
    my @a = 1, 2;
    bump-all(@a);
    bump-all(@a);
    say 'alias => ', @a.join(',');
    say 'immutable => ', (try { bump-all((1, 2)); 'wrote' }) // $!.message;
}
