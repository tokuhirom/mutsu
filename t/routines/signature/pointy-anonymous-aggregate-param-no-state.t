use Test;

# #22022: a pointy block's anonymous `%` / `@` parameter was read by the
# bare-sigil term parser, which also declared an anonymous `state` hash or
# array at the top of the enclosing block. Rakudo declares none. The phantom
# `state` made a module containing such a sub take the shared-body capture
# compile meant for `state` subs (#21821).
plan 10;

sub dump-ast(Str $code) {
    my $file = $*TMPDIR.add("mutsu-pointy-anon-{$*PID}.raku");
    $file.spurt: $code;
    LEAVE $file.unlink;
    run($*EXECUTABLE, '--dump-ast', $file.Str, :out, :err).out.slurp(:close);
}

for 'sub b() { -> % ( :@rgb! ) { @rgb } }',
    'sub b() { -> % { 1 } }',
    'sub b() { -> @, $y { $y } }',
    'sub b() { -> @ [ $x ] { $x } }' -> $code {
    unlike dump-ast($code), /'is_state: true'/, "no phantom state: $code";
}
like dump-ast('sub c() { push @, 1 }'), /'is_state: true'/,
    'a bare @ term still declares an anonymous state array';

my &h = -> % ( :@rgb! ) { @rgb };
is-deeply h({ rgb => [1, 2] }), [1, 2], 'a % sub-signature unpacks the hash';
my &g = -> @, $y { $y };
is g([1], 7), 7, 'an anonymous @ parameter binds positionally';
my &d = -> @ [ $x, $ ] { $x };
is d([4, 5]), 4, 'a [ ] sub-signature unpacks the array';

sub counter() { push @, 1 }
counter() for ^2;
is counter().elems, 3, 'a bare @ in a sub keeps its state across calls';
sub fresh() { (%)<a>++ }
fresh() for ^2;
is fresh(), 2, 'a bare % in a sub keeps its state across calls';
