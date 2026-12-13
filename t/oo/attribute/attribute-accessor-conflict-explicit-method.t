use Test;

# `has @.m; has %.m;` both want an accessor `m`. Rakudo rejects that only when
# it would have to generate the accessor: a method `m` declared in the class
# suppresses the generated ones (Opt::Handler declares `has @.modes; has
# %.modes;` and its own `method modes`).

plan 5;

class O {
    has @.m;
    has %.m;
    method m { %!m }
}
my $o = O.new(m => { a => 1 });
is-deeply $o.m, { a => 1 }, 'the explicit method answers';

class After {
    has @.n;
    has %.n;
    method n { @!n.elems }
}
is After.new.n, 0, 'a method declared after both attributes works too';

throws-like 'class Clash { has @.c; has %.c; }', Exception,
    message => /'both want an accessor method'/, 'without a method it is still an error';

throws-like 'class PrivOnly { has @.p; has %.p; method !p { 1 } }', Exception,
    message => /'both want an accessor method'/, 'a private method does not suppress it';

class One { has $.x; method x { 42 } }
is One.new(x => 1).x, 42, 'an explicit method still overrides a single accessor';
