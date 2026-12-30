use Test;

# `$x.VAR` on a variable holding a plain scalar, on its short path (#15829).

plan 23;

sub kind($c) { $c.^name }

my $x = 1;
my Int $typed;
my $none;
for ^2 {
    is $x.VAR.^name, 'Scalar', 'a variable holding an Int';
    is $x.VAR.name, '$x', '... and its name';
    is $typed.VAR.^name, 'Scalar', 'a typed variable without a value';
    is $none.VAR.name, '$none', 'an undefined variable';
}
{
    my $y := $x;
    is $y.VAR.name, '$x', 'a bound name reports the container it is bound to';
    $x = 'text';
    is $y.VAR.^name, 'Scalar', '... whatever it holds';
    $x = 2;
}
{
    my $lit := 5;
    is $lit.VAR.^name, 'Int', 'a name bound to a value has no container';
    my \term = 6;
    is term.VAR.^name, 'Int', 'nor has a term';
    constant CON = 7;
    is CON.VAR.^name, 'Int', 'nor a constant';
}
sub ro($p) { $p.VAR.^name }
sub rw($p is rw) { $p.VAR.name }
is ro($x), 'Scalar', 'a read-only parameter given a variable';
is rw($x), '$x', 'an `is rw` parameter reports the variable';
{
    my @k = (1, 2).map({ $_.VAR.^name });
    is-deeply @k, ['Int', 'Int'], 'a topic that is a value';
    my @v = 3, 4;
    my @c;
    for @v -> $e { @c.push($e.VAR.^name) }
    is-deeply @c, ['Scalar', 'Scalar'], 'a loop variable over an array';
}
{
    my class Holder {
        has $.attr = 3;
        method kind { $!attr.VAR.^name }
        method label { $!attr.VAR.name }
    }
    is Holder.new.kind, 'Scalar', 'an attribute';
    is Holder.new.label, '$!attr', '... and its name';
}
{
    my role Marked { method mark { 'marked' } }
    my $m = 1;
    $m.VAR does Marked;
    is $m.VAR.mark, 'marked', 'a role mixed into the container stays';
}
{
    my &closed = do { my $n = 9; -> { $n.VAR.name } };
    is closed(), '$n', 'a captured variable';
    my $s = 1;
    my $c = $s.VAR;
    $s = 8;
    is $c, 8, 'the container follows the variable';
}
{
    my atomicint $a = 0;
    $a⚛++;
    ⚛$a;
    is $a, 1, 'an atomic increment';
}
