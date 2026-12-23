use Test;

# A coercion into an enum that has no such value answers a Failure with an
# X::Enum::NoValue, as calling the enum does (#23389).

plan 17;

enum Num2 <A B>;
enum Txt (:C("current row"), :D("x"));

sub is-no-value($failure, $type, $value, $what) {
    subtest $what => {
        plan 4;
        isa-ok $failure, Failure, 'a Failure';
        my $e = $failure.exception;
        isa-ok $e, X::Enum::NoValue, 'its exception';
        ok $e.type === $type, 'the type';
        is $e.value, $value, 'the value';
        $failure.so;
    }
}

{
    sub f(Txt(Str) :$e) { $e }
    is-no-value f(:e<C>), Txt, 'C', 'a named parameter';
    is f(:e<x>), D, 'a value the enum has';
}
{
    sub f(Txt() $e) { $e }
    is-no-value f('C'), Txt, 'C', 'a positional parameter from Any';
    sub g(Num2(Int) $e) { $e }
    is-no-value g(7), Num2, 7, 'a parameter from Int';
    is g(1), B, 'an Int the enum has';
}
{
    my Num2(Int) $e = 7;
    is-no-value $e, Num2, 7, 'a variable';
    $e = 1;
    is $e, B, 'then a value the enum has';
}
{
    sub f(--> Num2(Int)) { 7 }
    is-no-value f(), Num2, 7, 'a return value';
    sub g(--> Num2(Int)) { 0 }
    is g(), A, 'a return value the enum has';
}
{
    my class K { has Num2(Int) $.e }
    is-no-value K.new(e => 7).e, Num2, 7, 'an attribute';
    is K.new(e => 1).e, B, 'an attribute value the enum has';
}
{
    is-no-value Num2(7), Num2, 7, 'a call of the enum';
    my $message;
    { my Num2(Int) $e = 7; $e.Str; CATCH { default { $message = .message } } }
    is $message, "No value '7' found in enum Num2", 'the message';
    multi f(Num2(Int) $e) { 'enum' }
    multi f(Str $s) { 'text' }
    is f(7), 'enum', 'the candidate is the one of the coercion';
}

# A candidate is chosen by the type of the argument, whether or not the
# conversion then works.
{
    my class Plain { }
    multi number(Rat(Str) $r) { $r.^name }
    multi number(Any $x) { 'any' }
    is number('abc'), 'Failure', 'a conversion that answers a Failure';
    is number('1.5'), 'Rat', 'and one that works';
    multi plain(Plain(Str) $p) { 'plain' }
    multi plain(Any $x) { 'any' }
    dies-ok { plain('abc') }, 'an impossible conversion dies';
}
