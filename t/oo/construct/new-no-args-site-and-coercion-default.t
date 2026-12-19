use Test;

# `Class.new` with no arguments is answered from the call site's
# construction memo (#22816); the instances must be the same as the
# general path's, and a coercion-typed default must still be coerced.

plan 11;

class P { has $.a; has int $.b; has $.c = 7; has Str $.s = "x" }

my @objs;
for ^5 { @objs.push: P.new }
is @objs.elems, 5, 'five constructions in a loop';
ok @objs[0] !=== @objs[1], 'each construction is a distinct object';
is @objs[4].a, Any, 'an untyped attribute with no default reads Any';
is @objs[4].b, 0, 'a native int attribute starts at 0';
is @objs[3].c, 7, 'a literal default is stored';
is @objs[2].s, "x", 'a typed literal default is stored';

class C { has Int() $.x = "42"; has $.y }
for ^3 {
    my $c = C.new;
    is-deeply $c.x, 42, "coercion-typed default is coerced (bare .new, pass $_)";
}
is C.new(y => 1).x.^name, 'Int', 'coercion-typed default is coerced when another attribute is given';

class D { has $.n; submethod TWEAK { $!n = 3 } }
is D.new.n, 3, 'a class with TWEAK still runs it';
