use Test;

# A CHECK phaser inside a string EVAL that rewrites `$*CU` makes the EVAL run
# the rewritten tree; the EVAL's value is that tree's last statement (#21225),
# as on rakudo, not Any.

plan 4;

my $rewrite = q:to/END/;
    use nqp;
    CHECK {
        sub replace($node) {
            if $node.^name eq 'RakuAST::ApplyDottyInfix'
                && $node.left.^name eq 'RakuAST::IntLiteral'
                && $node.left.value == 41 {
                nqp::bindattr(nqp::decont($node), RakuAST::ApplyDottyInfix,
                    '$!left', RakuAST::IntLiteral.new(42));
            }
            $node.visit-children(&replace);
        }
        replace($*CU);
    }
    END

is-deeply EVAL($rewrite ~ "41 .Str ~ '!';\n"), '42!',
    'the EVAL answers the rewritten tree\'s last value';

is-deeply EVAL($rewrite ~ "my \$x = 41 .Str; \$x ~ '?'\n"), '42?',
    'a tail after a declaration is the value too';

my $warned = False;
{
    CONTROL { when CX::Warn { $warned = True; .resume } }
    EVAL($rewrite ~ "41 .Str ~ '!';\n");
}
nok $warned, 'the tail is not sunk, so nothing warns';

is-deeply EVAL(q{CHECK { }; 41 .Str ~ '!'}), '41!',
    'an EVAL whose CHECK rewrites nothing keeps its own value';
