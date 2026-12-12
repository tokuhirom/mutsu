use Test;

# A string EVAL's own parse retains its source-syntax tree for `$*CU`
# (ADR-17558 §7.24). The EVAL'd code may use an operator its caller declared,
# which a re-parse of the source alone would not know.
plan 3;

sub infix:<foo>($a, $b) { $a ~ $b }

my $count;
my $got = EVAL q[CHECK { $count = $*CU.statement-list.statements.elems }; 1 foo 2];
is $count, 2, 'CHECK reads the $*CU of an EVAL that uses the caller\'s operator';
is $got, '12', 'and the EVAL runs';

my $rewritten;
EVAL q:to/END/;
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
    $rewritten = 41 .Str foo '!';
    END
is $rewritten, '42!', 'an EVAL runs the tree its CHECK rewrote';
