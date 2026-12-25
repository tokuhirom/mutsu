use Test;

# A `my subset` of a module or block is its own type: a class, or another
# module's subset, of the same name does not take its place (#24352).

plan 10;

module M {
    my subset E of Int;
    our sub scalar  { my E $x = 3; $x }
    our sub list    { my E @x = 1, 2; @x.List }
    our sub refused { my E $x = "a"; $x }
    our sub param(E $x) { $x }
    multi pick(E $x) { "E" }
    multi pick($x) { "any" }
    our sub picked($x) { pick($x) }
}
module N {
    my subset E of Str;
    our sub scalar  { my E $x = "a"; $x }
    our sub list    { my E @x = <a b>; @x.List }
    our sub param(E $x) { $x }
}
class E { }

is-deeply (M::scalar(), N::scalar()), (3, "a"), 'a variable of each subset';
is-deeply (M::list(), N::list()), ((1, 2), ("a", "b")), 'an array of each subset';
is-deeply (M::param(3), N::param("a")), (3, "a"), 'a parameter of each subset';
dies-ok { M::refused() }, 'the subset still refuses a value';
dies-ok { M::param("a") }, '... and an argument';
is-deeply (M::picked(3), M::picked("a")), ("E", "any"), 'a `multi` candidate of the subset';
is E.new.^name, 'E', 'the class keeps its name';

{
    my subset E of Int;
    my E $x = 4;
    is $x, 4, "a block's subset hides the class";
    dies-ok { $x = "a" }, '... and checks an assignment';
}
my E $e .= new;
isa-ok $e, E, 'after the block the name is the class again';
