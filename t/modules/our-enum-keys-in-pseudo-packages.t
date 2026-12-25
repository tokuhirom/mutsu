use Test;

# An `our` enum's keys are terms of its package, and an `our $x` is not the
# term `x` (#24142).

plan 27;

enum Color <red green>;

is OUR::red, 'red', 'OUR::key';
is GLOBAL::green, 'green', 'GLOBAL::key';
is OUR::<red>, 'red', 'OUR::<key>';
is OUR::{'green'}, 'green', 'OUR::{key}';
is GLOBAL::<red>, 'red', 'GLOBAL::<key>';
is OUR::('red'), 'red', 'OUR::(key)';
is ::('GLOBAL::red'), 'red', '::(GLOBAL::key)';
is ::('MY::red'), 'red', '::(MY::key)';
is OUR::Color::red, 'red', 'OUR::Enum::key';
is MY::red, 'red', 'MY::key';
is MY::<green>, 'green', 'MY::<key>';
is UNIT::red, 'red', 'UNIT::key';
is LEXICAL::red, 'red', 'LEXICAL::key';
ok OUR::.keys.grep('red'), 'the stash lists the key';

sub from-a-sub { OUR::green }
is from-a-sub, 'green', 'OUR::key in a routine';

module Inner {
    enum Size <small big>;
    our sub own { OUR::small }
    our sub other { OUR::red }
}
is Inner::own, 'small', "a module's own key";
nok Inner::other.defined, "the file's key is not the module's";

class Holder { enum State <on off>; method m { OUR::on } }
is Holder.m, 'on', "a class's key";

{ my enum Local <near far>; is MY::near, 'near', "a `my enum`'s key in its scope" }
nok OUR::<near>.defined, "a `my enum`'s key is no package symbol";
nok OUR::nowhere.defined, 'an unknown name';

module Vars {
    our $x = 2;
    our $y = 3;
    our sub y { 7 }
    our $z = 4;
    enum Z <z>;
}
throws-like { Vars::x }, Exception, message => /'Could not find symbol'/, 'Pkg::x is not $Pkg::x';
is $Vars::x, 2, 'the scalar itself';
is Vars::y, 7, 'the routine beside a scalar';
is Vars::z, 'z', 'the enum key beside a scalar';
is $Vars::z, 4, 'the scalar beside an enum key';
nok Vars::('x').defined, 'nor is Pkg::(x)';
