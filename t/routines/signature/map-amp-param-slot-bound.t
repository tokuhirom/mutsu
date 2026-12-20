use Test;

# A `&name` parameter of an inline `.map` block is read through its slot,
# and still binds only a Callable.

plan 9;

my @fs = (^4).map(-> $o { -> $x { $x * $o } });
my @c = 1, 2, 3, 4;

is ([+] @fs.kv.map(-> $i, &f { @c[$i] * f(2) })), 40, 'calls each bound &f';
is-deeply @fs.kv.map(-> $i, &f { &f.arity }).List, (1, 1, 1, 1), '&f read as a value';
is-deeply @fs.kv.map(-> $i, &f { my &h = &f; h(1) }).List, (0, 1, 2, 3),
    '&f copied into another &-variable';

sub f($x) { "outer f $x" }
is-deeply (1, &f).map(-> $i, &g { g($i) }).List, ('outer f 1',), 'a named sub as the bound callable';
is-deeply @fs.map(-> &f { f(3) }).List, (0, 3, 6, 9), 'single &f parameter';
is-deeply (2, -> $x { $x + 1 }).map(-> $i, &f { f($i) }).List, (3,),
    'the outer routine named like the parameter is not called';

throws-like { my @r = (1, 2).map(-> $i, &f { $i }) }, X::TypeCheck::Binding::Parameter,
    'a non-Callable bound to &f dies';
throws-like { my @r = (1,).map(-> &f { 1 }) }, X::TypeCheck::Binding::Parameter,
    'a single &f parameter rejects a non-Callable';

sub outer-call(&cb) { (^3).map(-> $i { cb($i) }).List }
is-deeply outer-call(-> $x { $x * 10 }), (0, 10, 20), 'an outer &cb still resolves inside the block';
