use Test;

# A `use`, `need` or `no` at the top of a unit does not keep its undeclared
# routines from being refused before the program runs (#24621).

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close), $proc.err.slurp(:close)
}

for 'use v6.d; say 5; ff(1)',
    'use v6.e.PREVIEW; say 5; ff(1)',
    'use Test; say 5; ff(1)',
    'use Test; say 5; say &ff',
    'use Test; say 5; class A { method m { ff(1) } }',
    '{ use Test; say 5; ff(1) }',
    'need Test; say 5; ff(1)',
    'no strict; say 5; ff(1)',
    'no worries; say 5; ff(1)',
    'use experimental :pack; say 5; ff(1)' -> $code {
    my ($out, $err) = run-code($code);
    is $out, '', "'$code' runs nothing";
    like $err, /'Undeclared routine'/, '... and names the undeclared routine';
}

# What such a unit may call.
for 'use v6.d; sub ff($x) { print $x }; ff(1)' => '1',
    'use Test; ff(1); sub ff($x) { print $x }' => '1',
    'use experimental :pack; print pack("C", 65).elems' => '1',
    'use Test; my enum E (|<aa bb>, cc => 7); print aa.Int, cc.Int' => '07',
    'use Test; my enum E (<aa bb> Z=> 3..*); print bb.Int' => '4',
    'use Test; my class T { method m { 6 } } for 1, 2; print T.m' => '6',
    'use Test; { my \Same = 1 }; print Same.Int' => '0',
    'use Test; BEGIN { OUR::<foo> := 3 }; print OUR::<foo>' => '3' {
    my ($out, $err) = run-code(.key);
    is $out, .value, "'{.key}' runs";
}

# mutsu runs on without a `Test::*` helper it cannot find (rakudo refuses the
# `use`), and cannot tell what that module would have brought in.
if $*RAKU.compiler.name eq 'mutsu' {
    my ($out, $err) = run-code('use Test::NoSuchHelper; print 5; ff(1) if 0');
    is $out, '5', 'the routine may be one of a missing Test helper';
}

done-testing;
