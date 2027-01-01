use Test;
plan 9;

# An assignment to a typed `@` attribute through its accessor checks the
# elements it makes, whatever the assigned value is (#26033).

my class P { has Int @.x; has int @.n }

sub refused($value, $what) {
    my $p = P.new(x => [7]);
    throws-like { $p.x = $value }, X::TypeCheck::Assignment, "$what is refused";
}

refused 'a', 'a string';
refused ('a',), 'a list of a string';
refused 'a'..'c', 'a range of strings';
refused set(1), 'a set';
refused {a => 1}, 'a hash';

my $p = P.new;
$p.x = 5;
is-deeply $p.x, Array[Int].new(5), 'one Int';
$p.x = 1..3;
is-deeply $p.x, Array[Int].new(1, 2, 3), 'a range of Ints';
$p.x = Nil;
is-deeply $p.x, Array[Int].new(Int), 'Nil';
dies-ok { $p.n = 'a' }, 'a string into a native array';
