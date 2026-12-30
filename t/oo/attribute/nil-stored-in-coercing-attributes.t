use Test;

plan 13;

# `$!x = Nil` resets a coercion-typed attribute to its target type, and a
# native one has no type object to hold.

class Coercing {
    has Str() $.text is rw = 1;
    has Int(Str) $.number = "5";
    has Str() $.named is default("d");
    method statement() { $!text = Nil; $!text }
    method expression() { ($!text = Nil).raku }
    method closure() { my &reset = { $!text = Nil }; reset(); $!text }
    method numeric() { $!number = "7"; $!number = Nil; $!number }
    method default() { $!named = 3; $!named = Nil; $!named }
}
is Coercing.new.statement.raku, 'Str', 'Str() resets to Str';
is Coercing.new.expression, 'Str', 'also as the value of the assignment';
is Coercing.new.closure.raku, 'Str', 'also in a closure';
is Coercing.new.numeric.raku, 'Int', 'Int(Str) resets to Int';
is Coercing.new.default, 'd', '`is default` goes first';

class Native {
    has int $.int = 1;
    has uint8 $.byte = 1;
    has num $.num = 1e0;
    has str $.str = "a";
    method int-nil() { $!int = Nil }
    method byte-nil() { $!byte = Nil }
    method num-nil() { $!num = Nil }
    method str-nil() { $!str = Nil }
    method int-type() { $!int = Int }
    method closure() { my &reset = { $!int = Nil }; reset() }
    method value() { say ($!int = Nil) }
    method kept() { try $!int = Nil; $!int }
}
my $native = Native.new;
for <int-nil byte-nil num-nil str-nil int-type closure value> Z
    ('(Nil) to int', '(Nil) to an unsigned int', '(Nil) to a num', '(Nil) to a str',
     '(Int) to int', '(Nil) to int', '(Nil) to int') -> ($method, $end) {
    throws-like { $native."$method"() }, Exception, "$method dies",
        message => "Cannot unbox a type object $end.";
}
is $native.kept, 1, 'and the attribute keeps its value';
