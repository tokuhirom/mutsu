use Test;

# A class body's `my regex` is the body's lexical `&name`: a regex literal in
# a method of the class calls it as `<name>` and `<&name>` (#21432).
# Expected answers are rakudo 2026.11's.

plan 9;

class C {
    my regex digits { \d+ }
    method plain($s)  { so $s ~~ /<digits>/ }
    method amp($s)    { so $s ~~ /<&digits>/ }
    method value($s)  { so $s ~~ &digits }
    method capture($s) { ~($s ~~ /<digits>/)<digits> }
    class Inner {
        method nested($s) { so $s ~~ /<digits>/ }
    }
}

ok C.plain('ab12'), '<name> in a method calls the class body my regex';
nok C.plain('ab'), '... and it is that regex';
ok C.amp('ab12'), '<&name> in a method calls it too';
ok C.value('ab12'), '&name as a value';
is C.capture('x42y'), '42', '<name> captures under its name';
ok C::Inner.nested('7'), "a nested class's method sees the outer body's my regex";

class D {
    regex digits { \d+ }
    method plain($s) { so $s ~~ /<digits>/ }
}
dies-ok { D.plain('ab12') }, 'a package-scoped regex is a method, not a lexical of the method';

C.plain('1');
dies-ok { so 'ab12' ~~ /<digits>/ }, 'outside the class the my regex is not in scope';
nok C.^can('digits'), 'the my regex is no method of the class';
