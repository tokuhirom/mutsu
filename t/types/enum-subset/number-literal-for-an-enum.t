use Test;

# A number written where a variable of an enum type takes it is refused at
# compile time, as for `my Int $x = 1.5`.

plan 12;

sub refused(Str $code, Str $suggested, Str $text) {
    throws-like $code, X::Syntax::Number::LiteralType,
        "refused: $code",
        message => { .words.join(' ').contains($text) },
        suggestiontype => $suggested;
}

refused 'enum C <R G>; my C $c = 5', 'Int',
    'Cannot assign a literal of type Int (5) to a variable ($c) of type C.';
refused 'enum C <R G>; my C $c; $c = 0', 'Int',
    'try to coerce the value with 0.C or C(0).';
refused 'enum C <R G>; my C $c; $c = 1.5', 'Cool',
    'Cannot assign a literal of type Rat (1.5) to a variable ($c) of type C.';
refused 'enum C <R G>; my C:D $c = R; $c = 1', 'C:D',
    'to a variable ($c) of type C:D.';
refused 'enum C (A => -1, B => 5); my C $c; $c = 5', 'Int', 'of type C.';
refused 'enum C <R G>; if 0 { my C $c; $c = 5 }', 'Int', 'of type C.';

lives-ok { EVAL 'enum C1 <R1 G1>; my C1 $c = C1(1); $c = R1' },
    'a value of the enum is taken';
lives-ok { EVAL 'enum C2 <R2 G2>; my C2 $c; my Int $d = 5; if 0 { $c = $d }' },
    'a value that is not written there is judged when it is stored';
is EVAL('enum C3 <R3 G3>; my C3() $c = 1; $c'), 'G3', 'a coercion type takes a number';
lives-ok { EVAL 'enum C4 <R4 G4>; my C4 $c; { my Int $c; $c = 5 }' },
    'the variable of an inner scope has its own type';

# An enum of strings is no number: its variables are judged at run time.
throws-like 'enum C5 (a5 => "x"); my C5 $c; $c = 1', X::TypeCheck::Assignment,
    'an enum of strings';
throws-like 'enum C6 <R6 G6>; my C6 $c; $c = "x"', X::TypeCheck::Assignment,
    'a string literal';
