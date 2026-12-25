use Test;

# A syntax error in a module names the module's file, not the program's (#23911).

plan 5;

my $dir = $*TMPDIR.add("mutsu-module-syntax-error-$*PID");
$dir.mkdir;
my $file = $dir.add('BrokenSyntaxMod.rakumod');
$file.spurt("unit module BrokenSyntaxMod;\nsub f \{ 1 \}\nmy \$x = ;\n");
LEAVE { $file.unlink; try $dir.rmdir }

sub err-of(*@args) {
    my $p = run $*EXECUTABLE, |@args, :out, :err;
    $p.out.slurp(:close);
    $p.err.slurp(:close)
}

for "use BrokenSyntaxMod", "require BrokenSyntaxMod", "require '$file'" -> $code {
    ok err-of("-I$dir", '-e', $code).contains(/'BrokenSyntaxMod.rakumod' [' (' \w+ ')']? ':3'/),
        "$code.words.head() names the module's file and line";
}

# rakudo wraps the error of `require` in an X::AdHoc, which has neither.
if $*RAKU.compiler.name eq 'rakudo' {
    skip 'X::AdHoc has no filename', 2;
}
else {
    try { require "$file" };
    is $!.filename, $file.absolute, '.filename';
    is $!.line, 3, '.line';
}
