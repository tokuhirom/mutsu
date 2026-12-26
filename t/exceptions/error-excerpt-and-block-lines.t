use Test;

# How an error shows its place: the excerpt of a compile error has the text on
# both sides of the mark, and the line of the mainline is the one that was
# running, also inside a bare block.

plan 26;

my $file = $*TMPDIR.add("mutsu-error-excerpt-{$*PID}.raku");
END .unlink with $file;

sub errors-of(Str $program) {
    $file.spurt: $program;
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    my $errors = $proc.err.slurp(:close);
    $proc.out.slurp(:close);
    $errors.subst(/ \e '[' <[\d;]>* m /, '', :g).subst($file.absolute, 'FILE', :g).subst('⏏', '<HERE>', :g)
}

given errors-of("say 1 1;\n") {
    like $_, /'Two terms in a row'/, 'two terms';
    like $_, /'------> say 1<HERE> 1;'/, '... with the text on both sides';
    like $_, /'FILE:1'/, '... at their line';
}

given errors-of("say 1;\nmy \$x = 5\nsay \$x;\n") {
    like $_, /semicolon/, 'a missing semicolon at the end of a line';
    like $_, /'------> my $x = 5<HERE>'/, '... points at the end of that line';
}

given errors-of("sub f(\$n) \{ \$n }\nf 3 \{ 4 }\n") {
    like $_, /'Unexpected block in infix position'/, 'a block after a term';
    like $_, /'FILE:2'/, '... at its line';
    like $_, /'------> f 3<HERE> { 4 }'/, '... between the term and the block';
}

given errors-of("if 3\nsay 5;\n") {
    like $_, /'Missing block'/, 'a condition with no block';
}

like errors-of("if 1 \{\n  say 1;\n"), /'FILE:3' \n '------> <BOL><HERE><EOL>'/,
    'the end of a file with a final newline';
like errors-of("say 1;\nsay :16<zz> + 1;\n"), /'------> say :16<zz><HERE> + 1;'/,
    'a digit that is none, after the number';
like errors-of("say :16<1__0>;\n"), /'------> say :16<HERE><1__0>;'/,
    'a malformed radix number, before its digits';
like errors-of("say :45<ab>;\n"), /'------> say :45<ab><HERE>;'/, 'a radix out of range';

given errors-of("my \$a = '" ~ 'x' x 60 ~ "'; say 1 1; say '" ~ 'y' x 60 ~ "';\n") {
    like $_, /'------> ' x ** 25..40 "'; say 1<HERE> 1; say '" y ** 20..40 $$/,
        'a long line is cut around the mark';
}

# --- the line of the mainline ---

sub mainline(Str $program) {
    errors-of($program).lines.grep(*.contains('in block <unit>')).tail.trim
}

is mainline("sub f \{ die 'x' }\n\{\n  f();\n}\n"), 'in block <unit> at FILE line 3',
    'a call in a bare block';
is mainline("sub f \{ die 'x' }\n\{\n  \{\n    f();\n  }\n}\n"), 'in block <unit> at FILE line 4',
    'a call in a nested bare block';
is mainline("sub f \{ die 'x' }\nmy \$r = do \{\n  1;\n  f();\n}\n"), 'in block <unit> at FILE line 4',
    'a call in a do block';
is mainline("sub f \{ die 'x' }\nif 1 \{\n  \{\n    f();\n  }\n}\n"), 'in block <unit> at FILE line 4',
    'a call in a bare block of an if';
is mainline("sub f \{ die 'x' }\n\n\nf();\n"), 'in block <unit> at FILE line 4',
    'a call outside a block';
is mainline("my \$x = 1;\n\{\n  \$x++;\n  die 'x';\n}\n"), 'in block <unit> at FILE line 4',
    'a die in a bare block';
is mainline("sub f(Int \$n) \{ \$n }\nmy \$t = 'a';\n\nf(\$t);\n"), 'in block <unit> at FILE line 4',
    'a refused argument';

given errors-of("sub f \{ die 'x' }\nsub g \{\n  \{\n    f();\n  }\n}\n\{\n  g();\n}\n") {
    like $_, /'in sub g at FILE line 4'/, 'the line of a sub with a bare block';
    like $_, /'in block <unit> at FILE line 8'/, '... and of the block that calls it';
}

# --- warnings ---

given errors-of("my %h; my \$p;\n\n%h\{\$p} = 1;\n") {
    like $_, /'uninitialized value $p of type Any'/, 'an undefined key';
    like $_, /'FILE line 3'/, '... warns at its line';
}

unlike errors-of("my %h;\n\{\n  \%h<a> = 1;\n}\nsay 2;\n"), /\S/, 'a sound program says nothing';
