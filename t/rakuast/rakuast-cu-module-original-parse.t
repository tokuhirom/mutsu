use Test;

# A module's own parse retains its source-syntax tree for `$*CU` (ADR-17558
# §7.23). The module imports while parsing, and its CHECK rewrites the
# method-call syntax it wrote; the load restarts from the rewritten tree.
plan 3;

my $dir = $*TMPDIR.add("cu-module-parse-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('CuModuleRewrite.rakumod').spurt(q:to/END/);
unit module CuModuleRewrite;
use nqp;
use Test;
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
our sub answer is export { 41 .Str }
END

my $result = run $*EXECUTABLE, "-I$dir", '-e', 'use CuModuleRewrite; print answer', :out, :err;
is $result.exitcode, 0, 'the importing module loads after CHECK rewrites its tree';
is $result.out.slurp(:close), '42', 'the module CHECK sees its written method-call syntax';
is $result.err.slurp(:close), '', 'the import and rewrite have no diagnostic';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
