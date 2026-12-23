use Test;

# `Name(...)` with a type `Name` in scope invokes the type; a sub of the same
# name is reachable as `&Name(...)` only.

plan 53;

sub refuses($code, $like, $desc) {
    my $message = '';
    { $code(); CATCH { default { $message = .message } } }
    like $message, $like, $desc;
}

sub num($x) { "sub $x" }
sub str($x) { "sub $x" }
sub int($x) { "sub $x" }
sub uint8($x) { "sub $x" }

refuses { num(3) }, /"Impossible coercion from 'Int' into 'num'"/, 'num(3) is a coercion';
refuses { int(3) }, /"from 'Int' into 'int': method int returned an instance of BOOTInt"/, 'int(3)';
refuses { int(3e0) }, /"from 'Num' into 'int': method int returned an instance of Int"/, 'int(3e0)';
refuses { uint8(300) }, /"into 'uint8'"/, 'uint8(300)';
refuses { str(3) }, /'cannot unbox to a native string'/, 'str(3)';
refuses { str("a") }, /'Cannot instantiate a native type'/, 'str("a")';
is &num(3), 'sub 3', '&num(3) is the sub';
is &str(3), 'sub 3', '&str(3) is the sub';
refuses { (num)(3) }, /"into 'num'"/, 'a parenthesized native type';
{ my $type = num; refuses { $type(3) }, /"into 'num'"/, 'a native type in a variable' }

class PlainRole { }
sub PlainRole($x) { "sub $x" }
refuses { PlainRole(3) }, /"Impossible coercion from 'Int' into 'PlainRole'"/, 'a class without a coercion';
is &PlainRole(3), 'sub 3', '&PlainRole(3) is the sub';
is (3, 4).map(&PlainRole), ('sub 3', 'sub 4'), '&PlainRole as a callback';
is PlainRole(Any).^name, 'PlainRole(Any)', 'a type object argument makes the coercion type';

class Called { method CALL-ME(*@a, *%h) { "called @a[] %h<k>" } }
sub Called(|) { 'sub' }
is Called(1, 2, k => 3), 'called 1 2 3', 'CALL-ME gets all arguments';
class Writes { method CALL-ME($x is rw) { $x = 5 } }
sub Writes($x) { 'sub' }
my $written = 1;
Writes($written);
is $written, 5, 'CALL-ME gets the container of an argument';

class Coerced { has $.v; method COERCE(Int $v) { self.new(:$v) } }
multi sub Coerced($x) { 'sub' }
is Coerced(3).v, 3, 'COERCE wins over a multi';

enum Letter <a b>;
sub Letter($x) { 'sub' }
is Letter(1), b, 'an enum';
subset Small of Int where * < 10;
sub Small($x) { 'sub' }
is Small(3), 3, 'a subset';
constant Alias = Int;
sub Alias($x) { 'sub' }
is Alias(3.5), 3, 'a constant naming a type';

class Outer { }
sub routine { sub Outer($x) { "in $x" }; Outer(3) }
refuses { routine() }, /"into 'Outer'"/, 'a sub nested below the type';

is Late(3), 'sub 3', 'a type declared after the call is not known there';
sub Late($x) { "sub $x" }
class Late { }

{
    sub Date($x) { 'sub' }
    sub Version($x) { 'sub' }
    is Date('2020-01-02'), Date.new(2020, 1, 2), 'Date(...)';
    is Version('1.2'), v1.2, 'Version(...)';
}

# Core types whose call used to be an unknown function.
is Version(3), v3, 'Version(3)';
is Version(3, 4), v3.4, 'Version(3, 4)';
isa-ok Duration(3), Duration, 'Duration(3)';
is Cool(3), 3, 'Cool(3)';
is Stringy('a'), 'a', 'Stringy("a")';
is-deeply Capture((1, 2)), \(1, 2), 'Capture((1, 2))';
is-deeply Pair((a => 3)), (a => 3), 'Pair of a pair';
is-deeply Range(1..3), 1..3, 'Range of a range';
for Pair, 'Pair', Signature, 'Signature', Callable, 'Callable' -> $type, $name {
    refuses { $type(3) }, /"Impossible coercion from 'Int' into '$name'"/, "$name\(3)";
}
refuses { Date(3) }, /"Impossible coercion from 'Int' into 'Date'"/, 'Date(3)';
refuses { Block(3) }, /'Cannot invoke a Block type object'/, 'Block(3)';

# A coercion takes no named arguments; `CALL-ME` does.
class WithNew { method new($x, :$a) { "new $x" } }
class WithCallMe { method CALL-ME($x, :$a) { "called $x $a" } }
role BareRole { }
subset TinyInt of Int where * < 10;
for WithNew, 'WithNew', BareRole, 'BareRole', TinyInt, 'TinyInt', Date, 'Date', Version, 'Version' -> $type, $name {
    refuses { $type(3, :a) }, /"Impossible coercion from 'Int' into '$name': named arguments passed"/,
        "$name\(3, :a)";
}
refuses { WithNew(:a) }, /"No such method 'CALL-ME' for invocant of type 'WithNew'"/, 'WithNew(:a)';
refuses { num(3, :a) }, /"into 'num': named arguments passed"/, 'num(3, :a)';
is WithCallMe(3, :a), 'called 3 True', 'CALL-ME takes a named argument';

# A module that exports a type and a routine of one name: the name is the type.
{
    my module A {
        enum Day is export <Mon Tue>;
        sub Day is export { 'sub Day' }
        class Kl is export { method m { 'm' } }
        sub Kl is export { 'sub Kl' }
        class Q::Leaf { }
        sub Leaf is export { 'sub Leaf' }
    }
    import A;
    is Day(1), Tue, 'Day(1) coerces to the exported enum';
    is &Day(), 'sub Day', '&Day() calls the routine';
    is Day.^name, 'Day', 'Day alone is the enum';
    ok Mon ~~ Day, 'Day in a smartmatch is the enum';
    is Kl.new.m, 'm', 'Kl alone is the exported class';
    is &Kl(), 'sub Kl', '&Kl() calls the routine';
    dies-ok { Kl(1) }, 'Kl(1) coerces';
    is Leaf, 'sub Leaf', 'a type only its package names leaves the routine';
}
