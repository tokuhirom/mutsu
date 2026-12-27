use Test;

# `is equiv` with a routine that is no operator gives an infix no precedence
# (#25012); a metaoperator over it has none either.

plan 12;

my $decl = 'sub f { }; sub infix:<xy>($a, $b) is equiv(&f) { "$a-$b" }; ';
for '1 xy 2', '1 Rxy 2', '(1,2) >>xy<< (2,3)', '(1,2) »xy» 3', '1 [xy] 2', '1 !xy 2' -> $use {
    throws-like $decl ~ $use, X::Comp, message => /'Missing infixish operator precedence'/, $use;
}
is (EVAL $decl ~ '((1,2) Zxy (2,3)).join("|")'), '1-2|2-3', 'Z has a level of its own';
is (EVAL $decl ~ '[xy] 1, 2'), '1-2', 'so has a reduction';

# The assignment form of a declared operator.
sub infix:<ab>($a, $b) { "$a-$b" }
{
    my $x = 1;
    &infix:<ab=>($x, 2);
    is $x, '1-2', '&infix:<ab=> assigns';
    my @x = 1, 2;
    infix:<ab=>(@x[1], 2);
    is-deeply @x, [1, '2-2'], 'to an element';
    my $y = 1;
    &infix:<Rab=>(2, $y);
    is $y, '1-2', '&infix:<Rab=> assigns to its second operand';
}
{
    sub infix:<cd=>($a, $b) { "$a+$b" }
    is &infix:<cd=>(1, 2), '1+2', 'a declared operator with a = in its name is itself';
}
