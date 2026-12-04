use lib 't/lib';
use Test;

# A declarator slang used inside an `EVAL` runs its actions in process while
# the `EVAL`'s code parses, and each package of that code composes when its
# body closes, as the program's and a module's do (ADR-19959). Checked against
# rakudo (RakuAST frontend).

plan 8;

my $collected = EVAL q[
    use ComposeCollectSlang;
    use ComposeCollectHOW;
    collector First { collected alpha { 'a' } }
    collector Second { collected beta { 'b' } }
    (First.HOW.collected.join(','), Second.HOW.collected.join(','), Second.beta).join('|');
];
is $collected, 'alpha|beta|b', 'each package of the EVAL collects its own routines';

package P {
    our $inner = EVAL q[
        use ComposeCollectSlang;
        use ComposeCollectHOW;
        collector Inner { collected gamma { 'g' } }
        Inner.^name ~ ':' ~ Inner.HOW.collected.join(',');
    ];
}
is $P::inner, 'P::Inner:gamma', 'a package of an EVAL run in a package is declared in it';

my $x = 5;
my $closed = EVAL q[
    use ComposeCollectSlang;
    use ComposeCollectHOW;
    collector Again { collected d { $x } }
    Again.d ~ Again.HOW.collected.join(',');
];
is $closed, '5d', "a method of such a package sees the EVAL's outer lexicals";

my $after = 41;
$after++;
is $after, 42, 'the frame that ran the EVAL is intact after it';

throws-like { EVAL q[class Again { }] }, X::Redeclaration,
    'a later EVAL declaring the same package is still a redeclaration';

is EVAL(q[First.alpha]), 'a', 'the package stays declared after its EVAL';

# A `Str.AST` unit's packages compose while `.AST` parses it, and its `EVAL`
# adopts them.
my $ast = Q[use ComposeCollectSlang; use ComposeCollectHOW;
collector AstFirst { collected eta { 'e' } }
collector AstSecond { collected theta { 't' } }
(AstFirst.HOW.collected.join(','), AstSecond.HOW.collected.join(','), AstSecond.theta).join('|')].AST;
is $ast.EVAL, 'eta|theta|t', 'a Str.AST unit composes its packages and its EVAL adopts them';

# A slang `use` inside an `EVAL` that hands the slang a routine of the
# `EVAL`'s code (`use M &name`) gets the routine, installed while the code
# parses.
is EVAL(q[sub integer { "i$^a" }; { use NumishHandlerSlang &integer; 5 }]), 'i5',
    'an EVAL hands its own routine to the slang it uses';
