use v6;
use Test;

# A composed character class that subtracts a named rule and then another
# bracketed set (`<+[\N] -d -[\h]>`) ends in `]`, but is not a purely
# bracketed composition: the named part was dropped, along with every part
# after it (#20628, TXN::Parser's `txnlib-string-char:common`).

plan 8;

grammar G {
    token d { '>' }
    token s { '/' }
    token a { <+[\N] -[\h] -d> }
    token b { <+[\N] -d -[\h]> }
    token c { <+[\N] -[\h] -d -[\\]> }
    token TOP { '<' <t> '>' }
    token t { <ch>+ }
    proto token ch {*}
    token ch:common {
        <+[\N]
         -[\h]
         -s
         -d
         -[\\]>
    }
    token ch:esc { \\ . }
}

nok G.parse('>', :rule<a>), 'named subtraction as the last part';
nok G.parse('>', :rule<b>), 'named subtraction followed by a bracket part';
nok G.parse(' ', :rule<b>), 'the bracket part after the named one still subtracts';
nok G.parse('>', :rule<c>), 'named subtraction between bracket parts';
nok G.parse('\\', :rule<c>), 'the last bracket part still subtracts';
ok G.parse('x', :rule<c>), 'a character outside every subtraction matches';
ok G.parse('<basic>'), 'a multi-line composition stops at the delimiter';
ok G.parse('<a\\ b/c>'.subst('/', '\\/')), 'escapes still alternate with the class';
