use Test;

# A declaration of a core operator replaces it where the core one was read, at
# its own level, and no other spelling of it (#23998).

plan 63;

sub gives(Str $code, $expected, Str $what = $code) {
    is-deeply EVAL($code), $expected, $what;
}

subtest 'levels at and above the word operators' => {
    plan 6;
    gives 'my @s; sub s($x) { @s.push: $x; $x }; proto infix:<aa>(|) is tighter(&infix:<or>) {*}; multi infix:<aa>($a, $b) { "r" }; s 1 aa 2; @s', [1];
    gives 'my @s; sub s($x) { @s.push: $x; $x }; sub infix:<aa>($a, $b) is tighter(&infix:<or>) { "r" }; s 1 aa 2; @s', [1];
    gives 'my @s; sub s($x) { @s.push: $x; $x }; sub infix:<aa>($a, $b) is looser(&infix:<or>) { "r" }; s 1 aa 2; @s', [1];
    gives 'sub infix:<aa>($a, $b) is equiv(&infix:<and>) { "r" }; my $x = 1 aa 2; $x', 1;
    gives 'sub infix:<aa>($a, $b) is tighter(&infix:<or>) { "r($a,$b)" }; (1, 2 aa 3, 4)', 'r(1 2,3 4)';
    gives 'sub infix:<aa>($a, $b) is tighter(&infix:<and>) { "r($a,$b)" }; (1 aa 2 and 3)', 3;
}

gives 'sub infix:«=>»($a, $b) { "in" }; my $x = 1; ($x => 2)', 'in';
gives 'multi infix:«=>»($a, $b) { "in" }; my $x = 1; ($x => 2)', 'in';
gives 'sub infix:«=>»($a, $b) { "in" }; (a => 2).key', 'a', 'a quoted key makes a Pair';
gives 'sub infix:«=>»($a, $b) { "in" }; ("a" => 2)', 'in';
gives 'multi infix:«=>»(Int $a, $b) { "in" }; ((1 => 2), ("x" => 3))', ('in', 'x' => 3);
gives 'sub infix:«=>»($a, $b) { "in" }; my %h; %h<a> = 3 => 4; %h', {a => 'in'};

gives 'sub infix:<xx>($a, $b) { "in" }; my $x = 1; ($x xx 2)', 'in';
gives 'multi infix:<xx>(Str $a, Int $b) { "in" }; ((1 xx 2).List, ("a" xx 2))', ((1, 1), 'in');
gives 'multi infix:<xx>(Str $a, Int $b) { "in" }; my $n = 0; ($n++ xx 3).List', (0, 1, 2);
gives 'multi infix:<xx>(Str $a, Int $b) { "in" }; my $x = "a"; ($x.uc xx 2).List', <A A>;
gives 'sub infix:<xx>(&a, $b) { [a(), a(), $b] }; my $n = 1; ($n++ xx 2)', [1, 2, 2],
    'xx hands its left side over unevaluated';
gives 'my &infix:<xx> = sub ($a, $b) { "in" }; (1 ~ 2 xx 3 ~ 4)', '1in4';

gives 'my &infix:<,> = sub (**@a) { "in" }; my $x = 3; ($x, 1)', 'in';
gives 'my &infix:<,> = sub (**@a) { "in" }; [1, 2]', ['in'];
gives 'sub infix:<,>(**@a) { "in@a.elems()" }; my $x = 3; ($x, 1)', 'in2';
gives 'sub infix:<,>(**@a) { "in@a.elems()" }; [1, 2, 3]', ['in3'];
gives 'sub infix:<,>(**@a) { "in@a.elems()" }; my @b = 1, 2, 3; @b', ['in3'];
gives 'sub infix:<,>(**@a) { "in@a.elems()" }; <a b c>', ('a', 'b', 'c'), 'a quote has no comma';
gives 'sub infix:<,>(**@a) { "in@a.elems()" }; [<a b c>]', ['a', 'b', 'c'], 'nor one in brackets';

gives 'my class Z {}; multi infix:<andthen>(Z $a, Z $b) { "in" }; (Z.new andthen 2)', 2;
gives 'my class Z {}; multi infix:<orelse>(Z $a, Z $b) { "in" }; (Z orelse 2)', 2;
gives 'my class Z {}; multi infix:<notandthen>(Z $a, Z $b) { "in" }; (Z notandthen 2)', 2;
gives 'my class Z {}; multi infix:<andthen>(Z $a, &b) { "in" ~ b() }; my $y = 5; ((Z.new andthen $y), (1 andthen $y), (1 andthen .succ))',
    ('in5', 5, 2);
gives 'my class Z {}; multi infix:<orelse>(Z $a, &b) { "in" ~ b() }; my $y = 5; ((Z.new orelse $y), (1 orelse $y), (Int orelse .^name))',
    ('in5', 1, 'Int');
gives 'my &infix:<andthen> = sub ($a, $b) { "($a×$b)" }; (1, 2 andthen 3, 4)', '(1 2×3 4)';
gives 'sub infix:<andthen>($a, $b) { "($a×$b)" }; (1, 2 andthen 3, 4)', '(1 2×3 4)';
gives 'sub infix:<orelse>($a, $b) { "($a×$b)" }; (1, 2 orelse 3, 4)', '(1 2×3 4)';
gives 'sub infix:<andthen>(*@a) { @a.elems }; (1 andthen 2 andthen 3)', 3;
gives 'sub infix:<andthen>($a, &b) { "[$a:{b($a)}]" }; (1 andthen $_ + 1)', '[1:2]';
gives 'sub infix:<and>($a, $b) { "in" }; (1, 2 and 3, 4)', (3, 4), 'and is no routine';

gives 'sub infix:<...>($a, $b) { "($a×$b)" }; (1, 2 ... 3, 4)', '(1 2×3 4)';
gives 'sub infix:<...>($a, $b) { "($a×$b)" }; (1 ... 3)', '(1×3)';
gives 'sub infix:<...>(**@a) { @a.elems }; (1 ... 2 ... 3)', 3;
gives 'multi infix:<...>(Str $a, Str $b) { "in" }; ((1 ... 3).List, ("a" ... "c"))', ((1, 2, 3), 'in');

gives 'my &infix:<∘> = sub ($a, $b) { "($a×$b)" }; 1 ~ 2 ∘ 3 ~ 4', '(12×3)4';
gives 'sub infix:<o>($a, $b) { "($a×$b)" }; 1 ~ 2 o 3 ~ 4', '(12×3)4';
gives 'sub infix:<∘>($a, $b) { "($a×$b)" }; 1 ~ 2 ∘ 3 ~ 4', '(12×3)4';
gives '(&uc o &lc)("a")', 'A', 'the core composition';

gives 'my &infix:<(elem)> = sub ($a, $b) { "in" }; (3 ∈ (1,), 3 (elem) (1,))', (False, 'in');
gives 'my &infix:<∈> = sub ($a, $b) { "in" }; (3 ∈ (1,), 3 (elem) (1,))', ('in', False);
gives 'sub infix:<(elem)>($a, $b) { "in" }; (3 ∈ (1,), 3 (elem) (1,))', (False, 'in');
gives 'sub infix:<∈>($a, $b) { "in" }; (3 ∈ (1,), 3 (elem) (1,))', ('in', False);
gives 'sub infix:<∋>($a, $b) { "in" }; ((3,) ∋ 1, (3,) (cont) 3)', ('in', True);
gives 'my &infix:<⊂> = sub ($a, $b) { "in" }; ((3,) ⊂ (1,), (3,) (<) (1,))', ('in', False);
gives 'sub infix:<*>($a, $b) { "in" }; (3 × 1, 3 * 1)', (3, 'in');
gives 'sub infix:<!=>($a, $b) { "in" }; (3 ≠ 1, 3 != 1)', (True, 'in');
gives 'sub infix:«<=»($a, $b) { "in" }; (3 ≤ 1, 3 <= 1)', (False, 'in');
gives 'sub infix:«>=»($a, $b) { "in" }; (3 ≥ 1, 3 >= 1)', (True, 'in');
gives 'sub infix:<≤>($a, $b) { "in" }; (3 ≤ 1, 3 <= 1)', ('in', False);

# The other spelling is the core operator in full: `.Numeric`, threading, and
# an error for an object that is no number.
{
    my $num = 'my class N { method Numeric { 7 } }; ';
    gives $num ~ 'multi infix:<×>(N $a, N $b) { "in" }; (N.new × N.new, N.new * N.new, N.new × 2, N.new * 2)',
        ('in', 49, 14, 14);
    gives $num ~ 'multi infix:<÷>(N $a, N $b) { "in" }; (N.new ÷ N.new, N.new / N.new, N.new ÷ 2, N.new / 2)',
        ('in', 1.0, 3.5, 3.5);
    gives $num ~ 'multi infix:<−>(N $a, N $b) { "in" }; (N.new − N.new, N.new - N.new, N.new − 2, N.new - 2)',
        ('in', 0, 5, 5);
    gives 'multi infix:<÷>(Str $a, Str $b) { "in" }; ((2 | 4) / 2).raku', 'any(1.0, 2.0)';
    gives 'multi infix:<×>(Str $a, Str $b) { "in" }; ("a" * 2) ~~ Failure', True;
    dies-ok { EVAL 'my class O { }; multi infix:<×>(O $a, O $b) { "in" }; O.new * 2' },
        '* over an object that is no number';
}

for 'my &infix:<~~> = sub ($a, $b) { 1 }', 'sub infix:<~~>($a, $b) { 1 }',
    'my &infix:<=> = sub ($a, $b) { 1 }', 'sub infix:<=>($a, $b) { 1 }',
    'sub infix:<:=>($a, $b) { 1 }' {
    throws-like $_, X::Syntax::Extension::SpecialForm, $_, category => 'infix';
}

# The operator `&&` begins as a routine's name does.
{
    my $n = 0;
    is-deeply ([\&&] 0, ++$n), (0, 0), 'a scan with &&';
    is $n, 0, 'which runs no operand it does not need';
}
