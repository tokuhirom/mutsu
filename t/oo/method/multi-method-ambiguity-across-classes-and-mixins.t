use Test;

# An ambiguous call to a `multi` method names the types of the arguments and
# lists only the candidates that tie. The later class (or mixin) is narrower
# in its invocant, so an inherited candidate that is narrower in an argument
# ties with it. Every expectation was read from rakudo.

sub refusal($code) {
    my $said = 'nothing thrown';
    {
        EVAL $code;
        CATCH { default { $said = .message } }
    }
    $said.subst(/ ' from ' \N+ /, '', :g).lines».trim.join(' | ')
}
sub answers($code, $expected, $about) { is EVAL($code), $expected, $about }
sub refuses($code, $expected, $about) { is refusal($code), $expected, $about }

my $tail = 'these signatures all match:';

refuses 'class C1 { multi method m(Int) { }; multi method m(Str) { }; multi method m(Int $y) { } }; C1.m(3)',
    "Ambiguous call to 'm(C1: Int)'; $tail | (C1 \$:: Int \$, *%_) | (C1 \$:: Int \$y, *%_)",
    'only the candidates that match are listed';
refuses 'class C2 { multi method m(Int) { "P" } }; class D2 is C2 { multi method m(Any) { "Q" } }; D2.new.m(3)',
    "Ambiguous call to 'm(D2: Int)'; $tail | (C2 \$:: Int \$, *%_) | (D2 \$:: \$, *%_)",
    'a parent narrower in the argument ties with the subclass';
answers 'class C3 { multi method m(Int) { "P" } }; class D3 is C3 { multi method m(Any) { "Q" } }; D3.new.m("x")',
    'Q', 'an argument only the subclass takes is no tie';

# An invocant written without a type is a Mu.
answers 'class I1 { multi method m($x: Int $a) { "untyped" }; multi method m(I1: Int $a) { "typed" } }; I1.new.m(3)',
    'typed', 'a typed invocant is narrower than an untyped one';
answers 'class I2 { multi method m($x: Int $a) { "untyped" }; multi method m(Int $a) { "none" } }; I2.new.m(3)',
    'none', 'so is an invocant that is not written';
answers 'class I3 { multi method m($x:) { "untyped" }; multi method m() { "none" } }; I3.new.m',
    'none', 'and without arguments';

# One role mixed in.
refuses 'role R1 { multi method k(Int, Any) { }; multi method k(Any, Int) { } }; (5 but R1).k(3, 4)',
    "Ambiguous call to 'k(Int+\{R1}: Int, Int)'; $tail | (Int+\{R1} \$:: Int \$, \$, *%_) | (Int+\{R1} \$:: \$, Int \$, *%_)",
    'a tie within a mixed-in role';

# Two roles mixed in one after the other: the second makes a subclass.
my $n = 0;
for 'Int' => '5', 'Str' => '"x"', 'Array' => '[1]' -> (:key($type), :value($base)) {
    my ($a, $b) = "A{++$n}", "B$n";
    my $roles = "role $a \{ multi method m(Int) \{ '$a' } }; role $b \{ multi method m(Any) \{ '$b' } }; my \$o = ($base but $a) but $b;";
    refuses "$roles \$o.m(3)",
        "Ambiguous call to 'm($type+\{$a}+\{$b}: Int)'; $tail | ($type+\{$a} \$:: Int \$, *%_) | ($type+\{$a}+\{$b} \$:: \$, *%_)",
        "an older role on $type narrower in the argument ties with the newer one";
}
answers 'role E1 { multi method m(Int) { "A" } }; role F1 { multi method m(Any) { "B" } }; ((5 but E1) but F1).m("x")',
    'B', 'an argument only the newer role takes';
answers 'role E2 { multi method m(Any) { "A" } }; role F2 { multi method m(Int) { "B" } }; my $o = (5 but E2) but F2; $o.m(3) ~ $o.m("x")',
    'BA', 'the newer role is the narrower one';
answers 'role E3 { multi method m(Int) { "A" } }; role F3 { multi method m(Int) { "B" } }; ((5 but E3) but F3).m(3)',
    'B', 'the same signature: the newer role';
answers 'role E4 { multi method m(Int:D) { "A" } }; role F4 { multi method m(Int) { "B" } }; ((5 but E4) but F4).m(3)',
    'B', 'a smiley of the older role does not decide';
answers 'role E5 { multi method m(Int $x where 3) { "A" } }; role F5 { multi method m(Int) { "B" } }; ((5 but E5) but F5).m(3)',
    'A', 'a where clause of the older role decides';
answers 'role E6 { multi method m(3) { "A" } }; role F6 { multi method m(Int) { "B" } }; ((5 but E6) but F6).m(3)',
    'A', 'so does a literal';
answers 'role E7 { method m(Int) { "A" } }; role F7 { multi method m(Any) { "B" } }; ((5 but E7) but F7).m(3)',
    'B', 'a newer multi hides an older only method';
refuses 'role E8 { method m(Int) { "A" } }; role F8 { multi method m(Str) { "B" } }; ((5 but E8) but F8).m(3)',
    'Cannot resolve caller m(Int+{E8}+{F8}:D: Int:D); none of these signatures matches: | (Int+{E8}+{F8} $:: Str, *%_)',
    'also where the multi does not take the arguments';

done-testing;
