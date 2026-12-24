use Test;

plan 13;

# a coercion type is no coercion when it is called: it answers its argument
is-deeply Int()("5"), "5", 'the argument of Int()';
is-deeply Int(Str)("5"), "5", 'the argument of Int(Str)';
is-deeply Str()(5), 5, 'the argument of Str()';
is-deeply Int()("a", "b"), ("a", "b"), 'several arguments are a List';
is-deeply Int()(Int), Int, 'a type object';
is-deeply Int().("5"), "5", 'called with .()';

{
    my $type = Int();
    is-deeply $type("5"), "5", 'a coercion type in a variable';
}

{
    my class A { }
    is-deeply A()(5), 5, 'the coercion type of a class';
    my subset S of Int where * > 3;
    is-deeply S()("5"), "5", 'the coercion type of a subset';
    my class Called { method CALL-ME($x) { "called with $x" } }
    is Called()(5), 'called with 5', 'the CALL-ME of the class it coerces to';
}

throws-like { my $type = Int(); $type() }, Exception,
    message => /"No such method 'CALL-ME' for invocant of type 'Int(Any)'"/, 'no argument';
throws-like { my $type = Int(); $type(:a) }, Exception,
    message => /"No such method 'CALL-ME' for invocant of type 'Int(Any)'"/, 'only a named argument';
throws-like { my $type = Int(); $type("1", :a) }, Exception,
    message => /"Impossible coercion from 'Str' into 'Int(Any)'"/, 'a named argument too';
