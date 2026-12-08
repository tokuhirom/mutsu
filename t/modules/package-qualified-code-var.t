use Test;

# `&GLOBAL::Pkg::name` is a term: a pseudo-package may be followed by any
# package path before the routine name (it used to stop at the first ordinary
# package and leave `::name` behind, "Two terms in a row").

plan 7;

&GLOBAL::Gq::f = sub { 42 };

ok &GLOBAL::Gq::f.defined, '&GLOBAL::Pkg::name reads the routine';
is &GLOBAL::Gq::f(), 42, 'and calls it';
is &GLOBAL::Gq::f.(), 42, 'and takes a postfix call';
my $c = &GLOBAL::Gq::f;
is $c(), 42, 'and binds to a variable';
is Gq::f(), 42, 'the package-qualified call sees it';
nok &GLOBAL::Gq::Deeper::g.defined, 'a deeper path that holds nothing is undefined';
ok &GLOBAL::Gq::f === &Gq::f, 'GLOBAL:: names the same entry as the bare package';
