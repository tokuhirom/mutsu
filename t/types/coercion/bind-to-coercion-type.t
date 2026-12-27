use Test;

# A bind converts nothing: a variable of a coercion type is bound to a value
# of the target or the source type as it is (#24990).
plan 14;

{ my Int() $x := "5"; is-deeply $x, "5", 'Int() binds a Str unconverted' }
{ my Str() $x := 5; is-deeply $x, 5, 'Str() binds an Int unconverted' }
{ my Int(Str) $x := "5"; is-deeply $x, "5", 'Int(Str) binds a value of its source type' }
{ my Int(Str) $x := 6; is-deeply $x, 6, '... and one of its target type' }
throws-like { my Int(Str) $x := 5.5 }, X::TypeCheck::Binding, '... and no other';
{ my Int:D() $x := "4"; is-deeply $x, "4", 'Int:D() binds a Str unconverted' }
{
    my $v = "5";
    my Int() $x := $v;
    $v = "6";
    is-deeply $x, "6", 'the variable shares the bound container';
    $x = "7";
    is-deeply $v, "7", '... in both directions';
}
{
    my subset Big of Int() where { $_ > 1 };
    my Big $x := "5";
    is-deeply $x, "5", 'a subset of a coercion type binds unconverted';
    throws-like { my Big $y := "0" }, X::TypeCheck::Binding, '... and checks its clause';
}
{ my Int() $x := Str; ok $x === Str, 'a type object of the source binds' }
{ my Int() $x = "5"; is-deeply $x, 5, 'an assignment converts' }
{ my Int() ($p, $q) := ("1", "2"); is-deeply $p, 1, 'a signature bind converts' }
is-deeply (-> Int() $x { $x })("5"), 5, 'a parameter converts';
