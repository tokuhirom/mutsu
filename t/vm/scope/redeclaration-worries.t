use Test;

# A variable declared twice in one scope is the same variable: a worry on
# standard error. The other kinds of redeclaration are refused (#23520).

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    ($out, $proc.err.slurp(:close))
}

sub worries(Str $code, *@symbols) {
    my ($, $err) = run-code($code);
    is-deeply $err.comb(/ "Redeclaration of symbol '" <( <-[']>+ /).sort.List,
        @symbols.sort.List, $code;
}

plan 5;

subtest 'a second declaration is a worry' => {
    worries 'my $x; my $x', '$x';
    worries 'my $x; state $x', '$x';
    worries 'our $x; my $x', '$x';
    worries 'my @a; my @a', '@a';
    worries 'my $*x; my $*x', '$*x';
    worries 'my &f; my &f', '&f';
    worries 'sub f { }; my &f', '&f';
    worries 'my $x; my $x; my $x', '$x', '$x';
    worries 'my ($x, $y); my $x', '$x';
    worries 'my $x = my $x = 3', '$x';
    worries '{ my $x; my $x }', '$x';
    worries 'while my $x = 0 { }; my $x', '$x';
    worries 'loop (my $i = 0; $i < 1; $i++) { }; my $i', '$i';
    worries 'loop (my $i = 0; $i < 1; $i++) { }; loop (my $i = 0; $i < 1; $i++) { }', '$i';
    worries q[EVAL 'my $x; my $x'], '$x';
    is run-code('my $x = 5; my $x; say $x')[0], "5\n", 'it names the variable that is there';
}

subtest 'a parameter counts' => {
    worries 'sub f($x) { my $x }', '$x';
    worries 'sub f(*@x) { my @x }', '@x';
    worries 'sub f(:x($y)) { my $y }', '$y';
    worries '-> $x { my $x }', '$x';
    worries 'for 1 -> $x { my $x }', '$x';
    worries 'if 1 -> $x { my $x }', '$x';
    worries 'given 1 -> $x { my $x }', '$x';
    worries 'class A { method m($x) { my $x } }', '$x';
}

subtest 'so does a variable a scope has by itself' => {
    worries 'my $_', '$_';
    worries '{ my $_ }', '$_';
    worries 'for 1 { my $_ }', '$_';
    worries 'sub f { my $/; my $! }', '$/', '$!';
}

subtest 'what is no redeclaration' => {
    worries 'my $x; { my $x }';
    worries 'my $x; sub f { my $x }';
    worries 'if my $x = 1 { my $x }';
    worries 'if 1 { my $_ }';
    worries '-> $x { my $_ }';
    worries '{ my $/ }';
    worries 'my $x; my @x; my %x; my &x';
    worries 'my $; my $';
    worries 'sub f(:x($y)) { my $x }';
    worries 'no worries; my $x; my $x';
    worries 'for 1, 2 -> $a { }; for 1, 2 -> $a { }';
    worries 'BEGIN { my $x }; my $x';
    worries 'my $x = BEGIN 3; say $x';
    worries 'my $x; my $s = supply { my $x }';
    worries 'class A { method m(A: $x) { my $self } }';
    worries 'constant a = 1; my $a';
}

subtest 'what is refused' => {
    sub refused(Str $code, Str $symbol, Str $what = 'symbol') {
        throws-like $code, X::Redeclaration, $code, :$symbol,
            message => /"Redeclaration of $what '$symbol'"/;
    }
    refused 'my $x; my ($x, $y)', '$x';
    refused 'my ($x, $x)', '$x';
    refused 'sub f($x) { my ($x, $y) }', '$x';
    refused 'my ($x) = 3; my ($x) = 4', '$x';
    refused 'my \a = 1; my \a = 2', 'a';
    refused '-> \a { my \a = 1 }', 'a';
    refused 'my $x; constant $x = 3', '$x';
    refused 'my &f; sub f { }', 'f', 'routine';
    refused 'my &f; our sub f { }', 'f', 'routine';
    refused 'my &f; multi f { }', 'f', 'routine';
    refused 'my &f; proto f {*}', 'f', 'routine';
    refused 'my &f; my token f { a }', 'f', 'routine';
    refused 'sub g(&f) { sub f { } }', 'f', 'routine';
    refused 'multi f { }; my &f', 'f', 'routine';
    throws-like 'our $i = 1; { $i; our $i = 2 }', X::Redeclaration::Outer,
        'our after a use of the outer variable';
    lives-ok { EVAL 'constant ab = 1; constant $ab = 2' }, 'a constant with a sigil and one without';
    lives-ok { EVAL 'multi infix:<gg>(Int $a, Int $b) { }; constant &infix:<hh> = &infix:<gg>; '
        ~ 'multi infix:<hh>(Str $a, Str $b) { }' }, 'another candidate under the second name of an operator';
    lives-ok { EVAL 'my \a = 1; { my \a = 2 }' }, 'a sigilless one in a block of its own';
    lives-ok { EVAL 'my &f; { sub f { } }' }, 'a routine in a block of its own';
}
