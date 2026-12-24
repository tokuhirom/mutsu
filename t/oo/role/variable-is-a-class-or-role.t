use Test;

# `my $x is T` for a class or a role T (#23529).

plan 16;

role Held { has $.held = 3; method twice { $!held * 2 } }
class Box { has $.v = 1 }

my $x is Held;
is $x.held, 3, 'an attribute of the role';
is $x.twice, 6, 'a method of the role';
ok $x ~~ Held, 'the variable does the role';

my $b is Box;
is $b.v, 1, 'an object of the class';
is $b.^name, 'Box', 'the name of the class';

class C is Held { }
is C.new.held, 3, 'a class that is a role';

throws-like 'my $a is readonly = 5;', X::Comp::Trait::Unknown, 'is readonly on a variable';
throws-like 'my $a is nonesuch;', X::Comp::Trait::Unknown, 'an unknown trait',
    message => /"Can't use unknown trait 'is' -> 'nonesuch' in"/;

# The type of an enum and of a subset.
subset Even of Int where * %% 2;
subset Small of Even where * < 10;
is Even.^mro.map(*.^name), 'Even Int Cool Any Mu', '.^mro of a subset';
is Small.^mro[0].^name, 'Small', '.^mro of a subset of a subset starts with it';
enum E (a => 'x');
ok Order ~~ Cool, 'Order ~~ Cool';
ok Order.isa(Cool), 'Order.isa(Cool)';
ok E ~~ Str, 'an enum of strings is a Str';
nok E ~~ Int, 'and no Int';
ok E.isa(Str), 'E.isa(Str)';

my subset :: of Int where * > 0;
pass 'my subset without a name';
