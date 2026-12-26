use Test;

# `s///` and `S///` on a topic that was never set work on Any and warn about an
# uninitialized value; `tr///` finds no method there (#24636).

plan 5;

sub ran(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close), $proc.err.slurp(:close)
}

for 's/a/b/; say "end"', 'my $r = S/a/b/; say "end"' -> $code {
    my ($out, $err) = ran $code;
    is $out, "end\n", "$code goes on";
    like $err, /'uninitialized value' .* 'of type Any in string context'/, '... and warns';
}
like ran('tr/a/b/; say "end"')[1], /"No such method 'trans' for invocant of type 'Any'"/,
    'tr/// has nothing to translate';
