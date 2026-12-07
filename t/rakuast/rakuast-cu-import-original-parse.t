use Test;

# An imported unit's source tree must remain available to CHECK. The child
# imports Test while parsing and rewrites the method-call syntax it wrote.
plan 3;

my $source = q:to/END/;
use Test;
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
say 41 .Str;
END

my $result = run $*EXECUTABLE, '-e', $source, :out, :err;
is $result.exitcode, 0, 'an imported unit finishes after CHECK rewrites its tree';
is $result.out.slurp(:close), "42\n", 'CHECK sees the written method-call syntax';
is $result.err.slurp(:close), '', 'the import and rewrite have no diagnostic';
