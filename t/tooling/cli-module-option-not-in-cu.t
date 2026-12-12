use Test;

# `-MFoo` loads and imports Foo for the program, but the program's `$*CU`
# lists only the statements the program wrote (#21119), as on rakudo. A CHECK
# rewrite of `$*CU` still runs with Foo imported.
plan 4;

my $dir = $*TMPDIR.add("m-option-cu-{$*PID}-{now.Int}");
$dir.mkdir;
$dir.add('PlusMinusCu.rakumod').spurt(q:to/END/);
unit module PlusMinusCu;
sub infix:<±>($a, $b) is export { "$a±$b" }
END

sub run-with(*@args) {
    my $proc = run $*EXECUTABLE, "-I$dir", |@args, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    $proc.exitcode == 0 ?? $out !! "exit {$proc.exitcode}: $err"
}

my $list = 'CHECK { say $*CU.statement-list.statements.map(*.^name).join(",") }; print 41 ± 2';
is run-with('-MPlusMinusCu', '-e', $list),
    "RakuAST::Statement::Expression,RakuAST::Statement::Expression\n41±2",
    'a -M module is no statement of $*CU';
is run-with('-MPlusMinusCu', '-MTest', '-e', 'BEGIN { 1 }; ' ~ $list),
    "RakuAST::Statement::Expression,RakuAST::Statement::Expression,RakuAST::Statement::Expression\n41±2",
    'nor are several, with a parse-time BEGIN in the program';
is run-with('-e', 'use PlusMinusCu; ' ~ $list),
    "RakuAST::Statement::Use,RakuAST::Statement::Expression,RakuAST::Statement::Expression\n41±2",
    'a written use still is';

my $rewrite = q:to/END/;
use nqp;
CHECK {
    sub replace($node) {
        if $node.^name eq 'RakuAST::ApplyDottyInfix'
            && $node.left.^name eq 'RakuAST::IntLiteral'
            && $node.left.value == 41 {
            nqp::bindattr(nqp::decont($node), RakuAST::ApplyDottyInfix,
                '$!left', RakuAST::IntLiteral.new(40));
        }
        $node.visit-children(&replace);
    }
    replace($*CU);
}
print 41 .Str ± 2;
END
is run-with('-MPlusMinusCu', '-e', $rewrite), '40±2',
    'a program CHECK rewrote runs with the -M module imported';

END {
    if $dir.d {
        .unlink for $dir.dir;
        $dir.rmdir;
    }
}
