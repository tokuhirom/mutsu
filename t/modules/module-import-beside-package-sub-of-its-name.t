use Test;
use lib 't/lib';
use AtomicRwTarget;

# Rakudo agrees with every answer here.

plan 9;

{
    is plain-value(), 0, 'an imported sub before a package declares one of its name';
    module SameName {
        my $plain = 7;
        our sub plain-value() { $plain }
    }
    is plain-value(), 0, '... still reads the variable of its module after it';
    is SameName::plain-value(), 7, "... and the package's sub reads the package's";
}

{
    module PrivateHelper {
        sub helper { 5 }
        our sub through-helper { helper() }
        is through-helper(), 5, 'a private sub is called in the package';
    }
    is PrivateHelper::through-helper(), 5, '... and by an `our` sub from outside';
}

{
    my %rec;
    multi trait_mod:<is>(Mu:U \type, :$rec!) { %rec{type.^name} = $rec.raku }
    {
        role InBody { also is rec{a => 1} }
        role InHeader is rec(2) { }
        class InClass is rec(3) { }
    }
    is %rec<InBody>, '${:a(1)}', "a trait with a value in a nested role's body";
    is %rec<InHeader>, '2', '... in its header';
    is %rec<InClass>, '3', '... and on a nested class';
}
throws-like 'multi trait_mod:<is>(Mu:U \t, :$rec!) { }; { role Bad is zork(1) { } }',
    X::Inheritance::UnknownParent, 'a trait nothing takes on a nested role';
