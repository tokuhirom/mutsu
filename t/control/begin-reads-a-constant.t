use Test;

# A BEGIN in a nested scope reads a constant of the unit. The constant is a
# term: nothing of the BEGIN may look for a variable `$c`.

plan 11;

constant c = "outer";
constant n = 5;
constant l = [1, 2];

{
    is (BEGIN c), "outer", 'a BEGIN in a block';
    my $x = BEGIN { n + 1 };
    is $x, 6, 'a BEGIN block in a block';
    ok (BEGIN l) === l, 'a constant that holds a container is the same object';
}

sub f { my $x = BEGIN c; $x }
is f(), "outer", 'a BEGIN in a sub';
is f(), "outer", 'the second call';

sub g { my $y; my $x = BEGIN { $y = n; $y }; $x }
is g(), 5, 'a BEGIN that assigns the constant to a variable of the sub';

class A {
    has $.x = BEGIN n;
    method m { BEGIN c }
}
is A.new.x, 5, 'a BEGIN in the default of an attribute';
is A.m, "outer", 'a BEGIN in a method';

{
    my &h = BEGIN { -> { c } };
    is h(), "outer", 'a closure a BEGIN makes';
}

{
    my $n = 3;
    BEGIN $n = 7;
    is $n, 3, 'a variable spelled like the constant is another one';
    is n, 5, 'and the constant keeps its value';
}
