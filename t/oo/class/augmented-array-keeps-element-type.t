use Test;
use MONKEY-TYPING;

# Augmenting Array or Hash takes no element type away (#25768).
plan 13;

augment class Array { method first-type { self.WHAT.of } }
augment class Hash { method first-type { self.WHAT.of } }

{
    my $a = Array[Int].new(1, 2);
    is $a.^name, 'Array[Int]', 'Array[Int].new';
    is-deeply $a.first-type, Int, 'the added method sees the type';
    throws-like { $a.push('x') }, X::TypeCheck::Assignment, 'push checks the type';
    is-deeply $a.List, (1, 2), 'and stores nothing';
    throws-like { Array[Int].new('x') }, X::TypeCheck::Assignment, 'new checks the type';
    is Array[Int](1, 2).^name, 'Array[Int]', 'a coercion';
    is Array[Int].new(:shape(2)).^name, 'Array[Int]', 'a shaped one';
}
{
    my $h = Hash[Int].new('a', 1);
    is $h.^name, 'Hash[Int]', 'Hash[Int].new';
    throws-like { $h<b> = 'x' }, X::TypeCheck::Assignment, 'a store checks the type';
    is Hash[Int, Int].new(1, 1).keys[0].^name, 'Int', 'Hash[Int, Int] keeps its key type';
}
{
    my class L is Array { }
    my $l = L[Int].new(1);
    is $l.^name, 'L[Int]', 'a class of the program that is an Array';
    throws-like { $l.push('x') }, X::TypeCheck::Assignment, 'checks the type too';
    my class A is Array[Int] { }
    throws-like { A.new(1).push('x') }, X::TypeCheck::Assignment, 'as does a subclass of Array[Int]';
}
