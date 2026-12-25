use Test;

# A curried expression in sink context makes a routine nobody calls.

plan 8;

sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

ok worries('$_ = 1; .grep: * > 1 and * < 5; $_ = 1').contains('Useless use of * < 5 in sink context'),
    'the right side of a loose "and"';
ok worries('*.foo.bar; $_ = 1').contains('Useless use of *.foo.bar in sink context'), 'a method chain';
ok worries('* + 1; $_ = 1').contains('Useless use of * + 1 in sink context'), 'an operator';
ok worries('1 .. *; $_ = 1').contains('Useless use of 1 .. * in sink context'), 'a range';

is worries('my $f = * + 1; $_ = 1'), '', 'an assigned one is used';
is worries('sub f { * + 1 }; f; $_ = 1'), '', 'a return value is used';

ok worries('/<?before a b>/').contains('Space is not significant here'), 'a space in a lookahead';
is worries('/<?before :s a b>/'), '', 'a space under :s in a lookahead';
