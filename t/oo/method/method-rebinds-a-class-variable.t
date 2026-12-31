use v6;
use Test;

# A `my` variable of a class body or a package block that a routine binds to
# another variable: everything that uses it sees that variable's container.

plan 9;

class Counter {
    my $x := 3;
    method rebind { my $n = 5; $x := $n }
    method write  { $x = 6; $x }
}
Counter.rebind;
is Counter.write, 6, 'a variable bound to a value is writable once a method binds it to a variable';

class Declared {
    my $x := 3;
    method rebind { $x := my $n = 5 }
    method write  { $x = 6; $x }
}
Declared.rebind;
is Declared.write, 6, 'and with the variable declared on the right';

class Follows {
    my $x := 3;
    method rebind { my $n = 5; $x := $n; $n = 8; $x }
    method read   { $x }
}
is Follows.rebind, 8, 'the class variable follows the one it is bound to';
is Follows.read, 8, 'and another method sees that';

module Pack {
    my $x = 3;
    our sub rebind { my $n = 5; $x := $n; $n = 8; $x }
    our sub step   { $x++; $x }
}
is Pack::rebind(), 8, 'the same for a variable of a module';
is Pack::step(), 9, 'which another sub changes';
is Pack::step(), 10, 'more than once';

class ToParameter {
    my $x = 3;
    method rebind($p) { $x := $p }
    method write      { $x = 4 }
}
ToParameter.rebind(7);
dies-ok { ToParameter.write }, 'bound to a read-only parameter it is read-only';

class Parent {
    my $x := 1;
    method rebind { my $n = 5; $x := $n }
    method write  { $x = 2; $x }
}
class Child is Parent {
    my $x := 9;
    method own { $x }
}
Child.rebind;
is-deeply (Child.write, Child.own), (2, 9), 'a variable of that name in a subclass is another one';
