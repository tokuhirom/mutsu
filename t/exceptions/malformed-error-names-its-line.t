use Test;

# "Malformed ..." names its line, and a failure of an `EVALFILE`d file names
# that file (#23881).

plan 10;

sub error-of($code) { try { EVAL $code; CATCH { default { return $_ } } } }

is error-of("1;\nmy \$x = ;").line, 2, 'Malformed initializer';
is error-of("1;\n1;\n:16\{}").line, 3, 'Malformed radix number';
is error-of("1;\nsub foo() returns !!! \{ }").line, 2, 'Malformed trait';
ok error-of("1;\nfoo(;").message.contains('starter was at line 2'), 'the line of the opener';

my $file = $*TMPDIR.add("mutsu-malformed-{$*PID}.raku");
$file.spurt("1;\nmy \$x = ;\n");
END { $file.unlink if $file }
{
    my $error;
    try { EVALFILE $file.absolute; CATCH { default { $error = $_ } } }
    isa-ok $error, X::Syntax::Malformed;
    is $error.filename, $file.absolute, 'the file of an EVALFILE';
    is $error.line, 2, 'and the line in it';
}
throws-like { my Array[Int] $x = [1] }, X::TypeCheck::Assignment,
    message => /'explicitly' \s 'typed array'/, 'the hint about a typed array';
throws-like { my Hash $x = [1] }, X::TypeCheck::Assignment,
    message => /'explicitly typed hash'/, 'and about a typed hash';
throws-like { my Array:D $x = Array }, X::TypeCheck::Assignment,
    message => /'explicitly' \s 'typed array'/, 'also for a type with a smiley';
