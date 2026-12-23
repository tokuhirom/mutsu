use Test;

# Calling a type with a written type name names a coercion type; a type object
# from anywhere else is a value to coerce (#23323).

plan 72;

sub warned(&code) {
    my @w;
    my $r = do {
        CONTROL { when CX::Warn { @w.push: .message.lines.head; .resume } }
        code();
    }
    ($r, @w.join('|'))
}

class Foo {}
class Called { method CALL-ME($x) { "called" } }
class Made { method COERCE($x) { self.new } }
role Plain {}
role Param[::T] {}
subset Even of Int where * %% 2;
subset AnInt of Int;
enum Colour <red green>;

# Written type names.
is Int(Any).^name, 'Int(Any)', 'Int(Any) is a coercion type';
is Int(Nil).^name, 'Int(Nil)', 'and Int(Nil)';
is Str(Int(Any)).^name, 'Str(Int(Any))', 'a nested one';
is Str(Foo()).^name, 'Str(Foo(Any))', 'nested, with the source left out';
is Int(Str:D).^name, 'Int(Str:D)', 'with a smiley';
is Foo(Int).^name, 'Foo(Int)', 'of a user class';
is Called(Int).^name, 'Called(Int)', 'even one with CALL-ME';
is Plain(Any).^name, 'Plain(Any)', 'of a role';
is AnInt(Any).^name, 'AnInt(Any)', 'of a subset';
is Colour(Any).^name, 'Colour(Any)', 'of an enum';
is Str(Param[Int]).^name, 'Str(Param[Int])', 'from a parameterized role';
constant C = Int;
is Str(C).^name, 'Str(Int)', 'a constant naming a type is a type name';
sub captured(::T $) { Str(T).^name }
is captured(3), 'Str(Int)', 'and so is a type capture';

# Type objects as values.
{
    my $a;
    my Int $i;
    my Str $s;
    is-deeply warned({ Int($a) }),
        (0, 'Use of uninitialized value $a of type Any in numeric context'),
        'Int($a) of an undefined variable is 0';
    is-deeply warned({ Str($i) }),
        ('', 'Use of uninitialized value $i of type Int in string context.'),
        'Str($i) is the empty string';
    is-deeply Int($i), Int, 'a type object of the type is itself';
    is-deeply Str($s), Str, 'also a Str';
    is-deeply Numeric($i), Int, 'also an Int for Numeric';
    is-deeply Bool($i), False, 'Bool($i)';
    is-deeply Array($a), [Any], 'Array($a) holds it';
    is-deeply List($a), (Any,), 'and List($a)';
    is-deeply Hash($a), {}, 'Hash($a) is empty';
    throws-like { Rat($a) }, X::Coerce::Impossible, 'Rat($a) is impossible',
        message => "Impossible coercion from 'Any' into 'Rat': no acceptable coercion method found";
    throws-like { Date($a) }, X::Coerce::Impossible, 'and Date($a)';
    throws-like { Int($s) }, Exception, 'Int of an undefined Str',
        message => "Cannot create an Int from a 'Str' type object";
    is-deeply warned({ AnInt($a) })[0], 0, 'a subset coerces it too';
    is-deeply warned({ UInt($a) })[0], 0, 'and UInt';
    throws-like { Foo($a) }, X::Coerce::Impossible, 'a class without a coercion method',
        message => "Impossible coercion from 'Any' into 'Foo': no acceptable coercion method found";
    throws-like { Plain($a) }, X::Coerce::Impossible, 'a role without one';
    is Called($a), 'called', 'CALL-ME is called';
    is Called((Int)), 'called', 'a parenthesized type name is a value';
    my $made = Int;
    isa-ok Made($made), Made, 'COERCE gets the type object';
    ok Made($made).defined, 'and builds one';
    my $foo = Foo;
    is-deeply Foo($foo), Foo, 'a type object of the class is itself';
    my %h;
    is-deeply warned({ Int(%h<x>) }),
        (0, q[Use of uninitialized value %h{'x'} of type Any in numeric context]),
        'a missing element';
    sub f($x) { Int($x) }
    is-deeply warned({ f(Any) })[0], 0, 'a parameter given a type object';
    is-deeply (Int, Str).map({ Array($_) }).List, ([Int], [Str]), 'the topic';
    sub g { Int }
    is-deeply Int(g()), Int, "a routine's answer";
}

# The answer has to be of the type.
class Wrong { method COERCE($x) { 5 } }
class WrongNew { method new($x) { 5 } }
class ToNil { method COERCE($x) { Nil } }
class ToInt { method COERCE($x) { Int } }
class ToSelf { method COERCE($x) { ToSelf } }
class HasFoo { method Foo { 5 } }
class HasPlain { method Plain { 5 } }
class StrInt { method Int { "5" }; method Bool { 5 }; method Set { 5 }; method Date { 3 } }
class TypeInt { method Int { Int } }
class Fails { method COERCE($x) { fail "bad" } }
role WrongRole { method COERCE($x) { 5 } }
class Picky { method COERCE(Str $x) { self.bless } }
class Picky2 { multi method COERCE(Str $x) { self.bless }; multi method new(Int $x) { 7 } }
class Dies { method COERCE($x) { die "bad" }; method new($x) { self.bless } }
sub impossible(&code, $from, $into, $hint, $name) {
    throws-like &code, X::Coerce::Impossible, $name,
        message => "Impossible coercion from '$from' into '$into': $hint";
}
impossible { Wrong(3) }, 'Int', 'Wrong', 'method COERCE returned an instance of Int', 'COERCE';
impossible { WrongNew(3) }, 'Int', 'WrongNew', 'method new returned an instance of Int', 'new';
impossible { ToNil(3) }, 'Int', 'ToNil', 'method COERCE returned a type object Nil', 'Nil';
impossible { ToInt(3) }, 'Int', 'ToInt', 'method COERCE returned a type object Int', 'a type object';
is-deeply ToSelf(3), ToSelf, 'the type object of the type itself is fine';
impossible { Foo(HasFoo.new) }, 'HasFoo', 'Foo', 'method Foo returned an instance of Int', "the value's method";
impossible { Plain(HasPlain.new) }, 'HasPlain', 'Plain', 'method Plain returned an instance of Int', 'for a role';
impossible { WrongRole(3) }, 'Int', 'WrongRole', 'method COERCE returned an instance of Int', "a role's COERCE";
impossible { Int(StrInt.new) }, 'StrInt', 'Int', 'method Int returned an instance of Str', 'method Int';
impossible { Bool(StrInt.new) }, 'StrInt', 'Bool', 'method Bool returned an instance of Int', 'method Bool';
impossible { Set(StrInt.new) }, 'StrInt', 'Set', 'method Set returned an instance of Int', 'method Set';
impossible { Date(StrInt.new) }, 'StrInt', 'Date', 'method Date returned an instance of Int', 'method Date';
is-deeply Int(TypeInt.new), Int, 'method Int answering Int';
{
    my $f = Fails(3);
    isa-ok $f, Failure, 'a Failure is handed on';
    $f.so;
}
impossible { Picky(3) }, 'Int', 'Picky', 'no acceptable coercion method found', 'COERCE refusing the value';
impossible { Picky2(3) }, 'Int', 'Picky2', 'method new returned an instance of Int', 'new after COERCE';
throws-like { Dies(3) }, X::AdHoc, 'an exception of COERCE is not swallowed', message => 'bad';
impossible { Even(3) }, 'Int', 'Even', 'method Int returned an instance of Int', 'outside the subset';
impossible { Foo(1, 2) }, 'List', 'Foo', 'no acceptable coercion method found', 'several arguments are a List';
sub param(Wrong() $x) { $x }
impossible { param(3) }, 'Int', 'Wrong', 'method COERCE returned an instance of Int', 'a coercing parameter';

# Named arguments.
impossible { Int(1, :a) }, 'Int', 'Int', 'named arguments passed', 'Int(1, :a)';
impossible { Set(1, 2, :a) }, 'List', 'Set', 'named arguments passed', 'Set(1, 2, :a)';
impossible { Hash(1, :a) }, 'Int', 'Hash', 'named arguments passed', 'Hash(1, :a)';
throws-like { Hash(:a) }, Exception, 'Hash(:a)',
    message => "No such method 'CALL-ME' for invocant of type 'Hash'";
throws-like { Map(a => 1) }, Exception, 'Map(a => 1)',
    message => "No such method 'CALL-ME' for invocant of type 'Map'";
is-deeply Hash("a" => 1), {a => 1}, 'a positional Pair is a value';

# Several arguments.
is-deeply Int(3, 4), 2, 'Int(3, 4) numifies the List';
is-deeply Str(3, 4), '3 4', 'Str(3, 4)';

# A type a routine shares its name with, or a constant holds.
class Early {}
throws-like { Early(3) }, X::Coerce::Impossible, 'a sub declared further down does not take the call';
is Early(Int).^name, 'Early(Int)', 'nor the coercion type';
sub Early($x) { "sub $x" }
is &Early(3), 'sub 3', 'it is &Early';
constant Alias = Foo;
is Alias(Int).^name, 'Foo(Int)', 'a constant holding a type';
is Array[Int](Any).^name, 'Array[Int](Any)', 'a parameterized type';
{
    my &Foo = { 'code' };
    my $foo = Foo.new;
    ok Foo($foo) === $foo, 'an &Foo variable does not take the call';
}
