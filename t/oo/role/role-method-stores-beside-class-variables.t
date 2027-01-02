use Test;

# A role's method means the variable around the role, also when the class that
# composes the role declares one of the name (#26157).

plan 42;

my $v = 1;
my @v = 1;
my %v = a => 1;

role Stores {
    method inc { $v++ }
    method set { $v = 5 }
    method plus { $v += 4 }
    method bound { my $r := $v; $r = 8 }
    method several { ($v, my $z) = 4, 5 }
    method block { -> { $v++ }() }
    method mapped { (1..3).map({ $v++ }).sink }
    method push { @v.push(4) }
    method key { %v<z> = 1 }
    method role-sees { "$v @v[] %v.keys.sort()" }
}
class Composes does Stores {
    my $v = 50;
    my @v = 60;
    my %v = b => 1;
    method class-sees { "$v @v[] %v.keys.sort()" }
}
class WithOurs does Stores {
    our $v = 50;
    our @v = 60;
    our %v = b => 1;
    method class-sees { "$v @v[] %v.keys.sort()" }
}

for Composes, WithOurs -> $class {
    my sub check($method, $expected) {
        $v = 1;
        @v = 1;
        %v = a => 1;
        $class."$method"();
        is $class.role-sees, $expected, "$class.^name(): $method";
    }
    check 'inc', '2 1 a';
    check 'set', '5 1 a';
    check 'plus', '5 1 a';
    check 'bound', '8 1 a';
    check 'several', '4 1 a';
    check 'block', '2 1 a';
    check 'mapped', '4 1 a';
    check 'push', '1 1 4 a';
    check 'key', '1 1 a z';
    is $class.class-sees, '50 60 b', "$class.^name(): the variables of the class";
    is $v, 1, "$class.^name(): the program's";
}

module M {
    my $v = 1;
    role In { method s { $v++ }; method sh { $v } }
    class Ch does In { my $v = 50; method csh { $v } }
    our sub run { Ch.s; "{Ch.csh} {Ch.sh} $v" }
}
is M::run, '50 2 2', 'in a module';

{
    my $w = 1;
    role Typed[::T] { method s { $w++ }; method sh { $w } }
    class OfInt does Typed[Int] { my $w = 50; method csh { $w } }
    OfInt.s;
    is "{OfInt.csh} {OfInt.sh} $w", '50 2 2', 'a role with a type parameter';
}
{
    my $w = 1;
    role Inner { my $w = 20; method a { $w++; $w } }
    role Outer does Inner { method s { $w++ }; method sh { $w } }
    class Both does Outer { my $w = 50; method csh { $w } }
    Both.s;
    is Both.a, 21, 'the role that another role does has its own';
    is "{Both.csh} {Both.sh} $w", '50 2 2', '... and the other one has not';
}
{
    my $w = 1;
    role Mixed { method s { $w++ }; method sh { $w } }
    class Base { my $w = 50; method csh { $w } }
    class Derived is Base does Mixed { my $w = 70; method d { $w } }
    Derived.s;
    is "{Derived.csh} {Derived.sh} {Derived.d} $w", '50 2 70 2', 'a class with a parent';
}
{
    my $w = 1;
    role Built { has $.a = $w++; submethod TWEAK { $w++ }; method opt($x = $w++) { $x } }
    class Builds does Built { my $w = 50; method csh { $w } }
    is Builds.new.a, 1, 'the default of an attribute';
    is $w, 3, '... and TWEAK';
    is Builds.opt, 3, 'the default of a parameter';
    is Builds.csh, 50, '... leave the class alone';
}

# The `gather` of a method means the class's `our` variables.
{
    class Gathers {
        our @v = 8, 9;
        our %v = k => 9;
        method read { gather { take %v<k> // 'none'; take $_ for @v }.join(' ') }
        method store { gather { @v.push(1); %v<z> = 1 }.sink }
        method delete { gather { %v<k>:delete }.sink }
        method own { my @v = 5; gather { take @v[0] }.join }
    }
    $v = 1;
    @v = 1;
    %v = a => 1;
    is Gathers.read, '9 8 9', 'a gather reads the variables of the class';
    Gathers.store;
    is @Gathers::v, (8, 9, 1), '... stores into the array';
    is %Gathers::v.keys.sort, <k z>, '... and the hash';
    Gathers.delete;
    is %Gathers::v.keys, <z>, '... deletes there';
    is Gathers.own, '5', '... and sees a nearer one of the method';
    is "@v[] %v.keys.sort()", '1 a', 'the ones of the program stay as they are';
    my $list = do { my @v = 3; my $g = Gathers.read; $g };
    is $list, 'none 8 9 1', 'a caller with one of the name';
}

# A `.map` of the role's method, when a module of the file reads the variable
# and once a thread ran.
{
    my $n = 1;
    my %h = a => 1;
    role Maps {
        method scalar { (1..3).map({ $n++ }).sink }
        method hash { (1..2).map({ %h{$_} = $_ }).sink }
    }
    class Mapped does Maps { our $n = 50; our %h = b => 1 }
    module Reads { our sub read { "$n" } }
    Mapped.scalar;
    is $n, 4, 'a .map beside a module that reads the variable';
    is $Mapped::n, 50, '... leaves the class alone';
    await start { 1 };
    Mapped.hash;
    is %h.keys.sort, <1 2 a>, 'a .map that stores into a hash after a start';
    is %Mapped::h.keys, <b>, '... leaves the class alone';
}
