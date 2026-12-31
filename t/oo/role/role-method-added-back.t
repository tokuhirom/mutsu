use Test;
use OO::Monitors;

# A role's method that `.^add_method` adds back to the class that composes the
# role still sees the role's body, not the class's (#25826). What rakudo 2026.11
# answers.

plan 13;

{
    my role P[$n] { method nm { $n } }
    my class A does P['role'] { my $n = 'class'; method cn { $n } }
    A.^add_method('nm2', A.^find_method('nm'));
    A.^add_method('cn2', A.^find_method('cn'));
    is A.new.nm2, 'role', 'a role method under another name reads the parameter of its role';
    is A.new.nm, 'role', '... and so does the one it was made from';
    is A.new.cn2, 'class', "a method of the class reads the class's variable";
}
{
    my role P { my $n = 'role'; method nm { $n } }
    my class A does P { my $n = 'class'; method cn { $n } }
    A.^add_method('nm2', A.^find_method('nm'));
    is A.new.nm2, 'role', "a variable of the role's body";
    is A.new.cn, 'class', "... beside the class's";
}
{
    my role P { my sub f { 'role' }; method nm { f } }
    my class A does P { my sub f { 'class' }; method cn { f } }
    A.^add_method('nm2', A.^find_method('nm'));
    is A.new.nm2, 'role', "a sub of the role's body";
}
{
    # OO::Monitors adds every method of a `monitor` back, wrapped in a lock.
    my role P[$n] {
        method nm { $n }
        multi method mm(Int) { "int $n" }
        multi method mm(Str) { "str $n" }
        method !pv { "private $n" }
        method cpv { self!pv }
    }
    my role T { has $.z; submethod TWEAK { $!z = 'tweaked' } }
    monitor M does P['role'] does T {
        my $n = 'class';
        method cn { $n }
    }
    my $m = M.new;
    is $m.nm, 'role', 'a role method of a monitor';
    is $m.cn, 'class', "... beside the monitor's own";
    is $m.mm(1), 'int role', 'a multi method of the role';
    is $m.mm('a'), 'str role', '... and its other candidate';
    is $m.cpv, 'private role', 'a private method of the role';
    is $m.z, 'tweaked', 'TWEAK of a second role';
    is M.^methods(:local).grep(*.name eq 'nm').elems, 1, 'the method is listed once';
}
