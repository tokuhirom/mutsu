use Test;

# `Int.new` and its like allocate their object themselves: the roles mixed into
# the type give it their attributes, but nothing runs the defaults. A type
# built by `Mu.new` runs them.

plan 15;

role R { has $.a = 5; has @.b = 1, 2 }
role D { has $.a is default(4) }
role T { has Int $.a = 4 }

{
    my $n = (Int but R).new(3);
    is $n, 3, 'Int.new makes its number';
    is-deeply $n.a, Any, '... with a role attribute that has no value yet';
    is-deeply $n.b, [], '... and an empty array attribute';
}
is-deeply (Int but D).new.a, 4, '`is default` answers for the missing value';
is-deeply (Int but T).new.a, Int, 'a typed attribute reads as its type';
is-deeply (Rat but R).new(1, 2).a, Any, 'Rat.new';
is-deeply (Array but R).new(1, 2).a, Any, 'Array.new';

{
    class C { has $.c = 7 }
    my $o = (C but R).new;
    is $o.a, 5, 'a class built by Mu.new runs the default of the role';
    is $o.c, 7, '... and its own';
    is-deeply (C but R).CREATE.a, Any, 'CREATE runs none';
    is-deeply (Int but R).CREATE.a, Any, '... of a core type either';
}

is (5 but R).a, 5, 'a role mixed into an object runs its default';

{
    my $code = { 1 } but R;
    is $code.clone.a, 5, 'a clone of a code object keeps the attributes';
}

throws-like { (Int but R).a }, Exception,
    'a type object has no attributes', message => /'Int+{R}'/;
is (Int but R).^name, 'Int+{R}', 'the type object still has its name';
