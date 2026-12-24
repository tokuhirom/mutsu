use Test;

# A `for` loop whose source evaluates to a Failure (#23496): a plain value is
# iterated, which throws; a container is one item.

plan 17;

sub f { fail 'boo' }
class A {
    has $.x;
    method m { fail 'boo' }
    method over { $!x = f(); my $n = 0; for $!x { $n++ }; $n }
}

my $ran = 0;
throws-like { for f() { $ran++ } }, X::AdHoc, message => 'boo', 'a call';
throws-like { for (f) { $ran++ } }, X::AdHoc, message => 'boo', 'a call without parentheses';
throws-like { for (f()) { $ran++ } }, X::AdHoc, message => 'boo', 'a call in parentheses';
throws-like { for f() -> $x { $ran++ } }, X::AdHoc, message => 'boo', 'a loop parameter';
throws-like { my @a = do for f() { $ran++ } }, X::AdHoc, message => 'boo', 'do for';
throws-like { $ran++ for f() }, X::AdHoc, message => 'boo', 'the statement modifier';
throws-like { for A.m { $ran++ } }, X::AdHoc, message => 'boo', 'a method call';
throws-like { for +"x" { $ran++ } }, X::Str::Numeric, 'a failed conversion';
throws-like { my @a = 1, 2; for @a[*-5] { $ran++ } }, X::OutOfRange, 'an index out of range';
throws-like { for @::('nosuch') { $ran++ } }, X::NoSuchSymbol, 'a symbolic name nothing has';
is $ran, 0, 'no body ran';

sub items(&loop) { my $n = 0; loop({ $n++ }); $n }
{
    my $x = f();
    is items(-> &c { for $x { c() } }), 1, 'a scalar holding a Failure is one item';
    my @a;
    @a[0] = f();
    is items(-> &c { for @a[0] { c() } }), 1, 'so is an element';
    is items(-> &c { for $(f()) { c() } }), 1, 'and an itemized call';
    is A.new.over, 1, 'and an attribute';
}
is f().item.^name, 'Failure', '.item of a Failure is the Failure';
is (f(), 2).map({ 1 }).elems, 2, 'a Failure in a list is an item';
