use lib 't/lib';
use Test;

# A class written with a `DECLARE`d declarator whose body holds a plain `my`
# variable composes at parse time and runs the variable's initializer when
# the program reaches it. That run keeps the HOW instance the parse-time
# compose built: a fresh HOW lost what `compose` stored on it (Qwiratry's
# molds, kept on its `transformer` HOW). Checked against rakudo.

plan 4;

use DeclareHowKeepsComposeState;

keepstate Plain { }
keepstate WithLexical { my $count = 10; method count { $count } }

is Plain.HOW.stash(Plain).join(','), 'a,b', 'a declarative body keeps the HOW compose filled';
is WithLexical.HOW.stash(WithLexical).join(','), 'a,b', 'so does a body with a my variable';
is WithLexical.new.count, 10, "the body's my variable is initialized";
ok WithLexical.new.HOW === WithLexical.HOW, 'an instance sees the same HOW';
