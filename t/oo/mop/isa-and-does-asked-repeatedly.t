use Test;

# `.isa(T)` and `.does(T)` asked again and again: the answer is remembered per
# receiver's class and type, and must change when a type does.
plan 54;

role Walks { }
role Flies { }
role Named[::T] { }
class Animal { }
class Bird is Animal does Walks { }
class Eagle is Bird does Flies does Named[Int] { }
class Rock { }

# Each question three times from one place: the first is answered in full.
sub isa(Mu \v, Mu \t)  { (^3).map({ v.isa(t) }).unique.join(' ') }
sub does-it(Mu \v, Mu \t) { (^3).map({ v.does(t) }).unique.join(' ') }

my $e = Eagle.new;
is isa($e, Eagle),  'True',  'an object is of its class';
is isa($e, Bird),   'True',  'and its parent';
is isa($e, Animal), 'True',  'and that one\'s';
is isa($e, Any),    'True',  'and Any';
is isa($e, Mu),     'True',  'and Mu';
is isa($e, Rock),   'False', 'but not of another class';
is isa($e, Int),    'False', 'nor of a built-in one';
is isa($e, Walks),  'False', 'nor of a role';
is isa(Eagle, Bird), 'True',  'a class is of its parent';
is isa(Bird, Eagle), 'False', 'but not of its child';
is isa(Eagle, Eagle), 'True', 'and of itself';
is does-it($e, Flies),  'True',  'an object does a role of its class';
is does-it($e, Walks),  'True',  'and of its parent';
is does-it($e, Eagle),  'True',  'and its class';
is does-it($e, Animal), 'True',  'and a parent';
is does-it($e, Rock),   'False', 'but not another class';
is does-it(Bird.new, Flies), 'False', 'nor a role only a child has';
is does-it($e, Named[Int]), 'True',  'a parameterized role';
is does-it($e, Named[Str]), 'False', 'with its parameter';
is does-it(Eagle, Flies), 'True', 'a class does its role';
is does-it(Rock, Flies), 'False', 'and another does not';
is does-it(Rock.new, Positional), 'False', 'nor a built-in role';

{
    my @seen = (Eagle.new, Rock.new, Bird.new, 3, 'x', Eagle, Animal.new).map({ .isa(Bird) });
    is-deeply @seen, [True, False, True, False, False, True, False],
        'receivers of many classes at one place';
    my @types = (Eagle, Bird, Rock, Animal, Int, Mu).map({ $e.isa($_) });
    is-deeply @types, [True, True, False, True, False, True], 'and many types';
}

{
    my $mixed = Rock.new but Flies;
    is does-it($mixed, Flies), 'True', 'a role mixed into an object';
    is does-it(Rock.new, Flies), 'False', 'is not in the others of its class';
    is isa($mixed, Rock), 'True', 'which it still is of';
    my $r = Rock.new;
    is does-it($r, Walks), 'False', 'before a mixin';
    $r does Walks;
    is does-it($r, Walks), 'True', 'and after it';
}

{
    class Own { method isa($t) { "own {$t.^name}" }; method does($) { 'mine' } }
    is isa(Own.new, Rock), 'own Rock', 'an isa of the class itself';
    is does-it(Own.new, Rock), 'mine', 'and a does';
    class Child is Own { }
    is isa(Child.new, Rock), 'own Rock', 'also inherited';
    class Part { multi method isa(Rock:U) { 'rock' } }
    is Part.new.isa(Rock), 'rock', 'a multi that takes one type';
    is Part.new.isa(Rock), 'rock', 'each time';
    is Part.new.isa(Part), True, 'and leaves the others to Mu';
}

{
    subset Big of Int where * > 10;
    class Num2 is Int { }
    is isa(Rock.new, Big), 'False', 'a subset';
    is isa(Rock.new, 'Rock'), 'True', 'a name';
    is isa(Eagle.new, 'Bird'), 'True', 'of a parent too';
    is isa(Eagle.new, 'Rock'), 'False', 'or not';
}

{
    my @a;
    for ^2 -> $i {
        my $c = $i ?? do { my class Local is Rock { }; Local } !! do { my class Local { }; Local };
        @a.push: $c.new.isa(Rock) for ^2;
    }
    is-deeply @a, [False, False, True, True], 'two classes of one name';
}

{
    my $late := Metamodel::ClassHOW.new_type(:name<Late>);
    $late.^add_parent(Animal);
    $late.^compose;
    is isa($late, Animal), 'True', 'a class made at run time';
    is isa($late.new, Bird), 'False', 'and its object';
    EVAL 'class Rock2 is Rock { }; is Rock2.new.isa(Rock), True, "a class declared later"';
    is isa(Rock.new, Animal), 'False', 'leaves the old answers';
}

{
    class Holder { has $.thing handles <isa> = Eagle.new }
    is isa(Holder.new, Bird), 'True', 'an isa handed to an attribute';
    class List2 is Array { }
    is isa(List2.new, Array), 'True', 'a class made from Array';
    is does-it(List2.new, Positional), 'True', 'does its roles';
    is isa(List2.new, Hash), 'False', 'and is no Hash';
}

{
    is $e.?isa(Bird), True, 'with .?';
    dies-ok { $e.isa }, 'a type is needed';
    my $m = 'isa';
    is $e."$m"(Bird), True, 'by name';
    is $e.isa(Bird) && $e.isa(Animal), True, 'two in a row';
}

{
    my $made := Metamodel::ClassHOW.new_type(:name<Made>);
    role Swims { }
    class Fish does Swims { }
    # (Rakudo has no `isa` for it before it gets a parent.)
    try isa($made, Fish);
    try does-it($made, Swims);
    $made.^add_parent(Fish);
    is isa($made, Fish) ~ does-it($made, Swims), 'TrueTrue', 'a class asked before it gets a parent';
    $made.^compose;
    is isa($made.new, Fish) ~ does-it($made, Fish), 'TrueTrue', 'and is composed';
}
