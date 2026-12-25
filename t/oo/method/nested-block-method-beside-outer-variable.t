use v6;
use Test;

# A block of a class body has a variable of its own that its method reads, and a
# variable of the same name lives outside the class. Another statement of the
# body that shadows the outer one must not turn it into a variable of the class
# (#23667).

plan 12;

my Str $typed;
class Typed {
    {
        my Typed $typed;
        method instance { $typed //= self.new }
        isa-ok Typed.instance, Typed, 'a typed block variable, inside the block';
    }
}
isa-ok Typed.instance, Typed, 'a typed block variable, after the class';
nok $typed.defined, 'the outer typed variable is untouched';

my $x = 1;
class Counter {
    {
        my $x = 5;
        method next { $x++ }
        Counter.next;
        is $x, 6, 'the method wrote the variable of its block';
    }
    {
        my $x = 9;
        is Counter.next, 6, 'called from a block with another variable of the name';
        is $x, 9, 'which stays as it is';
    }
    is Counter.next, 7, 'called from the body itself';
}
is Counter.next, 8, 'called from outside';
is $x, 1, 'the outer variable is untouched';

my $y = 1;
class Outer {
    method next { $y++ }
    {
        my $y = 9;
        is Outer.next, 1, 'a method that reads the outer variable, past a shadowing block';
    }
}
is Outer.next, 2, 'and after the class';
is $y, 3, 'it wrote the outer variable';
