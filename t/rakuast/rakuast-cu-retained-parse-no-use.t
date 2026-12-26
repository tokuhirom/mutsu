use Test;

# The child has no imports or parse-time BEGIN effects. Its CHECK reads the
# original parse's RakuAST tree, whose method-call syntax must remain intact.
plan 6;

my $code = 'CHECK { say $*CU.statement-list.statements[*-1].expression.^name }; 41 .Str';
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
is $proc.exitcode, 0, 'the compilation unit finishes';
is $proc.out.slurp(:close), "RakuAST::ApplyDottyInfix\n", 'CHECK sees the source method-call tree';
is $proc.err.slurp(:close), '', 'there is no compile-time diagnostic';

# A CHECK phaser may rewrite the retained tree. This child has no `use` or
# BEGIN, so it exercises the retained tree rather than the replay path.
my $rewrite = q:to/END/;
CHECK {
    use nqp;
    sub walk($n) {
        if $n.^name eq 'RakuAST::ApplyDottyInfix'
            && $n.left.^name eq 'RakuAST::IntLiteral' && $n.left.value == 41 {
            nqp::bindattr(nqp::decont($n), RakuAST::ApplyDottyInfix, '$!left',
                RakuAST::IntLiteral.new(42));
        }
        $n.visit-children(&walk);
    }
    walk($*CU);
}
say 41 .Str;
END
my $rewritten = run $*EXECUTABLE, '-e', $rewrite, :out, :err;
is $rewritten.exitcode, 0, 'CHECK can rewrite the original parse tree';
is $rewritten.out.slurp(:close), "42\n", 'the rewritten tree runs';
is $rewritten.err.slurp(:close), '', 'the rewrite has no diagnostic';
