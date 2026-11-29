use Test;

# Prefix `~` asks its user-override questions by pre-interned symbol
# (#19644): whether the program declared a `prefix:<~>` candidate, and
# whether a grammar's cursor class overrides `Str`/`Stringy`. These pin that
# each answer still reaches the coercion.

plan 7;

grammar G {
    token TOP { <word> }
    token word { \w+ }
}

my $m = G.parse('hello');
is ~$m, 'hello', 'a plain parse cursor stringifies to its text';
is ~$m<word>, 'hello', 'a capture stringifies to its text';

grammar GStr {
    token TOP { \w+ }
    method Str { 'overridden' }
}
is ~GStr.parse('abc'), 'overridden', 'a grammar overriding Str answers ~$match';

'xyz' ~~ /\w+/;
is ~$/, 'xyz', '~$/ after a plain match';

class Thing { has $.v }
is ~Thing.new(v => 1).v, '1', 'no user prefix:<~> yet: the plain coercion';

multi sub prefix:<~>(Thing $t) { 'thing:' ~ $t.v }
is ~Thing.new(v => 2), 'thing:2', 'a user prefix:<~> candidate is honored';
is ~'plain', 'plain', 'a Str still coerces to itself beside a user candidate';
