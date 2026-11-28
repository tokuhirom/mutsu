use Test;

# An argument-less method call on Nil that Nil does not answer itself yields
# Nil; the names Nil does answer keep their own results (#12917's early
# Nil-absorb lane must agree with the full dispatch).

plan 16;

is Nil.ast.raku, 'Nil', 'an unknown method is absorbed';
is Nil.made.raku, 'Nil', 'and another';
my $absorbed = (^3).map({ Nil.ast }).elems;
is $absorbed, 3, 'absorbed on every call from one site';

grammar G { token TOP { <a> }; token a { a } }
class A {
    method TOP($/) { make $<properties><tag>.ast }
}
is G.parse('a', :actions(A)).made.raku, 'Nil', 'a missing capture chain ends in Nil';

is Nil.gist, 'Nil', '.gist renders Nil';
nok Nil.defined, '.defined is False';
nok Nil.so, '.so is False';
is Nil.elems, 1, '.elems treats Nil as one item';
is Nil.keys.raku, '()', '.keys is the empty List';
is Nil.hash.raku, '{}', '.hash is the empty Hash';
is Nil.WHAT.raku, 'Nil', '.WHAT is Nil';
is Nil.IO.raku, 'IO::Path', '.IO is the IO::Path type object';
nok Nil.EXISTS-POS(0), 'EXISTS-POS answers False';
dies-ok { Nil.BIND-POS(0, 1) }, 'BIND-POS dies';

{
    my $warned = 0;
    my $v = do {
        CONTROL { when CX::Warn { $warned++; .resume } }
        Nil.Num
    };
    is $v, 0e0, 'a Cool coercion resumes with its zero';
    is $warned, 1, 'and warns';
}
