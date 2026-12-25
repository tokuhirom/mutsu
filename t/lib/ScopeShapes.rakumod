unit module ScopeShapes;
use Test;

#| Run every program of one file of the scope-shape table (ADR-23781 D8,
#| scripts/scope-shapes.py) and compare the lines that differ from Rakudo with
#| the list of known differences. Only a difference that is not listed fails: a
#| listed one that is gone is reported, so that a fix elsewhere need not know
#| the list.
sub scope-shapes-ok(Str $declaration) is export {
    my $file = "t/fixtures/scope-shapes/$declaration.txt".IO;
    my @shapes = $file.slurp.split(/^^ '=== '/).skip;
    plan +@shapes;
    for @shapes -> $shape {
        my ($scope, $rest) = $shape.split("\n", 2);
        my ($program, $answer) = $rest.split("\n--- rakudo\n");
        my ($expected, $known) = $answer.split("--- differs\n");
        my @expected = $expected.lines;

        my $process = Proc::Async.new: $*EXECUTABLE, '-', :w;
        my $printed = '';
        $process.stdout.tap: { $printed ~= $_ };
        $process.stderr.tap: -> $ { };
        my $done = $process.start;
        await $process.print: $program;
        $process.close-stdin;
        # A program that dies printed too little, which is what is compared.
        my $ = await $done;
        my @got = $printed.lines;

        my @differs = @expected.keys
            .grep({ (@got[$_] // '') ne @expected[$_] })
            .map({ @expected[$_].split('=')[0] }).unique;
        @differs.push: 'extra output' if @got > @expected;
        # Rakudo wrote the table: for it no difference is known.
        my @known = $*RAKU.compiler.name eq 'rakudo' ?? () !! $known.lines;
        is-deeply @differs.grep(* ∉ @known).List, (), "$declaration / $scope"
            or diag "Expected:\n$expected\nGot:\n$printed";
        my @gone = @known.grep(* ∉ @differs);
        diag "$declaration / $scope: no longer differs: @gone.join(', '). "
            ~ 'Update the list: scripts/scope-shapes.py known MUTSU' if @gone;
    }
}
