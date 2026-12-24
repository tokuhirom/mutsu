use Test;

# A duplicate method is reported at the name of the second declaration.
plan 6;

sub report($code) {
    my $p = run $*EXECUTABLE, '-c', '-e', $code, :out, :err;
    $p.out.slurp(:close);
    $p.err.slurp(:close)
}
like report("class A \{\n method x \{\}\n method x \{\}\n}"), / 'at -e:3' /, 'method';
like report("class A \{\n submethod x \{\};\n\n submethod x \{\}\n}"), / 'at -e:4' /, 'submethod';
like report("grammar A \{\n token x \{ a }\n token x \{ b }\n\n}"), / 'at -e:3' /, 'token';
like report("role A \{\n method !x \{\}\n method !x \{\}\n}"), / 'at -e:3' /, 'private method';
like report("class A \{\n method x \{\}; method x \{ 2 }\n}"),
    / 'method x {}; method ' .* 'x { 2 }' /, 'the line is quoted';
like report("\nclass A \{\n multi method x \{\}\n method x \{\}\n}"), / 'at -e:2' /,
    'a multi beside an only method is reported at the class';
