use Test;

# A routine that declares a `my sub` installs it on entry and drops it on
# exit. Method calls made before, between and after such calls answer the
# same, and declarations that do change methods are seen at once.

plan 25;

my class T { method n { 'outer' } }
my class A {
    has Int $.i is rw = 1;
    method plus(Int $x) { $!i + $x }
    method store($x) { $!i = $x; $!i }
    method result($x --> Int) { $x }
    method helper($x) { helper($x) }
    method class-name { T.new.n }
    multi method kind(Int) { 'Int' }
    multi method kind(Str) { 'Str' }
}
sub helper($x) { "file $x" }

my $a = A.new;
sub with-sub($v) { my sub inner($w) { $w + 1 }; inner($v) + $a.plus($v) }
sub with-shadow { my sub helper($x) { "inner $x" }; helper(1) ~ ', ' ~ $a.helper(1) }
sub with-class { my class T { method n { 'inner' } }; T.new.n ~ ', ' ~ $a.class-name }
sub with-multi { my multi pick(Int) { 'i' }; my multi pick(Str) { 's' }; pick(1) ~ pick('a') ~ $a.kind('a') }

for 1 .. 3 -> $round {
    is with-sub(2), 6, "round $round: a my sub beside a method call";
    is $a.plus(2), 3, "round $round: the method after it";
    is with-shadow(), 'inner 1, file 1', "round $round: a method keeps the sub of its own scope";
    is with-class(), 'inner, outer', "round $round: and the class of its own scope";
    is with-multi(), 'isStr', "round $round: inner multis beside a multi method";
}

throws-like { with-sub(1); $a.plus('x') }, X::TypeCheck::Binding::Parameter, 'the argument check stays';
throws-like { with-sub(1); $a.store('x') }, X::TypeCheck::Assignment, 'so does the one of an attribute';
throws-like { with-sub(1); $a.result('x') }, X::TypeCheck::Return, 'and the one of a result';

{
    my grammar G { token TOP { <word> \d }; token word { x } }
    sub with-token { my token word { y }; ('y' ~~ /^ <word> $/).so }
    for 1, 2 {
        ok with-token(), 'a my token is used inside its routine';
        is ~G.parse('x1'), 'x1', 'the grammar has its own';
    }
}

# A method added while a routine with a `my sub` runs.
sub adds-a-method {
    my sub answer { 42 }
    A.^add_method('late', method { answer() });
    A.^compose;
    $a.late
}
is (try $a.late) // 'none', 'none', 'no such method yet';
is adds-a-method(), 42, 'a method added beside a my sub';
is $a.late, 42, 'is there afterwards, with the sub it closes over';
