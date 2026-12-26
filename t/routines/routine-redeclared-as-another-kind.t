use Test;

# A scope cannot declare one name both as a multi and as an only routine. The
# unit is refused before it runs.

plan 17;

sub refused($code, $desc) {
    my $*RAN = False;
    my $error;
    { EVAL "\$*RAN = True; $code"; CATCH { default { $error = .gist } } }
    ok (!$*RAN and $error.defined and $error.contains('Redeclaration of routine')), $desc
        or diag $error // 'no error';
}

refused 'multi f { }; sub f { }',             'a sub after a multi';
refused 'sub f { }; multi f { }',             'a multi after a sub';
refused 'proto f(|) {*}; sub f { }',          'a sub after a proto';
refused 'sub f { }; proto f(|) {*}',          'a proto after a sub';
refused 'proto f(|) {*}; proto f(|) {*}',     'a second proto';
refused 'multi f { }; proto f(|) {*}',        'a proto after a multi';
refused 'sub f { ... }; multi f { }',         'a multi after a stub';
refused 'my &f; multi f { }',                 'a multi after a code variable';
refused 'my regex f { a }; multi f { }',      'a multi after a regex';
refused 'multi f { }; my regex f { a }',      'a regex after a multi';
refused '{ sub f { }; multi f { } }',         'in a block';
refused 'class A { multi sub f { }; sub f { } }', 'in a class';
refused 'sub g(&f) { multi f { } }',          'a multi after a parameter';

is EVAL('multi f($) { 1 }; multi f($, $) { 2 }; f(1, 2)'), 2, 'several multis';
is EVAL('proto f(|) {*}; multi f($) { 1 }; f(1)'), 1, 'a proto and its multi';
is EVAL('multi f { 1 }; { sub f { 2 }; f }'), 2, 'an inner scope is another scope';
is EVAL('sub f { ... }; sub f { 3 }; f'), 3, 'a stub and its body';
