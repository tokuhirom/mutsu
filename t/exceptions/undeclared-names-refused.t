use Test;

# Undeclared names are refused before the program runs (#24595).

sub refusal(Str $code) {
    my $error;
    { EVAL 'BEGIN $*RAN = False; $*RAN = True; ' ~ $code; CATCH { default { $error = $_ } } }
    $error
}

my $*RAN = False;

for '__FILE__', 'FOO(1)', 'say STDERR', '&f = 1', 'my $c = &NOPE' -> $code {
    $*RAN = False;
    my $error = refusal($code);
    isa-ok $error, X::Undeclared::Symbols, "'$code' is refused";
    nok $*RAN, "... before anything ran";
}

my $both = refusal('nope(1); say $missing');
isa-ok $both, X::Undeclared, 'an undeclared variable is reported before an undeclared routine';
is $both.?symbol, '$missing', '... by name';

lives-ok { EVAL 'sub FOO($x) { $x }; FOO(1)' }, 'a declared capitalised sub is called';
lives-ok { EVAL 'FOO(1); sub FOO($x) { $x }' }, '... also when it is declared later';
lives-ok { EVAL 'Int(1); my &f; &f = { 1 }; f()' }, 'types and declared code variables';

done-testing;
