use Test;

# `cas` stores into a variable, an attribute or an element: the declared type
# is checked, `Nil` resets the container to its default, and the answer is what
# the block answered.

plan 48;

sub refused(&code, $message, $what) {
    code();
    flunk $what;
    CATCH { default { is .message, $message, $what } }
}

class S {
    has $.x is rw = 5;
    has Int $.i is rw = 1;
    has $.d is default(42) is rw = 1;
    has Int:D $.dd is rw = 1;
    has Str() $.c is rw = 'a';
    has Str $!s = 'a';
    has Int $.pos where * > 0 = 1;
    has atomicint $.n = 0;
    method add($step) { cas $!x, -> $v { $v + $step }; $!x }
    method nil() { my $r = cas $!x, { Nil }; ($r, $!x).raku }
    method same() { my $r = cas $!x, { $_ }; ($r, $!x).raku }
    method typed-nil() { cas $!i, { Nil }; $!i.raku }
    method typed-nil3() { cas $!i, 1, Nil; $!i.raku }
    method bad() { cas $!i, { 'x' } }
    method bad3() { cas $!i, 1, 'x' }
    method default() { cas $!d, { Nil }; $!d }
    method default3() { cas $!d, 1, Nil; $!d }
    method definite() { cas $!dd, { Nil } }
    method coercion() { cas $!c, { 5 }; $!c.raku }
    method where() { cas $!pos, { -1 } }
    method where-ok() { cas $!pos, { 5 }; $!pos }
    method taken() { my $t; cas $!x, -> $h { $t = $h; $h ~ 'z' }; ($t, $!x).raku }
    method topic() { my @r; for 7..8 { cas $!x, { @r.push($_); 'q' }; @r.push($_) }; @r.raku }
    method list() { cas $!x, -> $h { [1, 2] }; $!x.raku }
    method two() { my ($a, $b); cas $!x, { $a = $_; $b = 9; 1 }; ($a, $b, $!x).raku }
    method other() { cas $!x, -> $v { $!s = 'w'; 2 }; ($!s, $!x).raku }
    method retried() {
        my $n = 0;
        cas $!x, -> $v { $n++; $!x = 77 if $n == 1; $v + 100 + $n };
        ($n, $!x).raku
    }
    method dies() { try cas $!x, { die 'oops' }; ($!.message, $!x).raku }
    method succ() { cas $!s, { .succ }; $!s }
    method given(&f) { cas $!x, &f; $!x }
    method count() { cas $!n, { $_ + 1 }; cas $!n, $!n, 9; $!n }
    method raced() {
        $!i = 0;
        await (^4).map: { start { for ^200 { cas $!i, -> $v { my $q = $v; $q + 1 } } } };
        $!i
    }
}

is S.new.add(4), 9, 'a block using a parameter of the method';
is S.new.nil, '(Any, Any)', 'Nil resets an attribute';
is S.new.same, '(5, 5)', 'the same value back';
is S.new.typed-nil, 'Int', 'Nil resets a typed attribute to its type';
is S.new.typed-nil3, 'Int', 'and in the form with three arguments';
refused { S.new.bad }, 'Type check failed in assignment to $!i; expected Int but got Str ("x")',
    'a value of another type';
refused { S.new.bad3 }, 'Type check failed in assignment to $!i; expected Int but got Str ("x")',
    'a value of another type, three arguments';
is S.new.default, 42, 'Nil resets to `is default`';
is S.new.default3, 42, 'and in the form with three arguments';
dies-ok { S.new.definite }, 'a :D attribute refuses Nil';
is S.new.coercion, '5', 'a coercion type accepts the value as it is';
dies-ok { S.new.where }, "the attribute's where clause";
is S.new.where-ok, 5, 'a value the where clause accepts';
is S.new.taken, '(5, "5z")', 'the block writes a variable of the method';
is S.new.topic, '[5, 7, "q", 8]', 'the topic outside the block is kept';
is S.new.list, '$[1, 2]', 'an array is itemized';
is S.new.two, '(5, 9, 1)', 'two variables of the method';
is S.new.other, '("w", 2)', 'the block writes another attribute';
is S.new.retried, '(2, 179)', 'a change in between starts over';
is S.new.dies, '("oops", 5)', 'a block that dies stores nothing';
is S.new.succ, 'b', '.succ';
is S.new.given(* + 2), 7, 'a WhateverCode';
is S.new.given(sub ($v) { return $v * 3 }), 15, 'a sub';
is S.new.count, 9, 'an atomicint';
is S.new.raced, 800, 'four threads';

class Stack {
    has $!head = 0;
    method pop { cas $!head, { fail 'empty' } }
}
{
    my $r = Stack.new.pop;
    isa-ok $r, Failure, 'a block that fails';
    is $r.exception.message, 'empty', 'answers its Failure';
}

class Parent {
    has Int $!q = 1;
    method pq { cas $!q, { $_ + 1 }; $!q }
    method pb { cas $!q, { 'x' }; $!q }
    method assigned { $!q = 5; $!q }
    method misassigned { $!q = 'x' }
}
class Child is Parent {
    has Str $!q = 'z';
    method cq { cas $!q, { $_ ~ 'y' }; $!q }
}
{
    my $o = Child.new;
    is ($o.pq, $o.cq, $o.pq).raku, '(2, "zy", 3)', 'private attributes of one name in parent and child';
    refused { $o.pb }, 'Type check failed in assignment to $!q; expected Int but got Str ("x")',
        "the parent's type decides in the parent's method";
    is $o.assigned, 5, 'and for a plain assignment';
    refused { $o.misassigned },
        'Type check failed in assignment to $!q; expected Int but got Str ("x")',
        'which refuses by that type';
}

role R { has Int $!w = 1; method up { cas $!w, { $_ + 1 }; $!w }; method bad { cas $!w, { 'x' } } }
class RC does R { }
is RC.new.up, 2, 'an attribute of a role';
dies-ok { RC.new.bad }, 'and its type';

{
    my $y = 1; cas $y, { Nil }; is $y.raku, 'Any', 'Nil resets a variable';
    my Int $i = 1; is (cas $i, { Nil }).raku, 'Nil', "the answer is the block's";
    is $i.raku, 'Int', 'Nil resets a typed variable';
    my $d is default(7) = 1; cas $d, { Nil }; is $d, 7, 'Nil resets to `is default`';
    my Str() $s = 'a'; cas $s, 'a', 5; is $s.raku, '5', 'a coercion type accepts the value as it is';
    refused { cas $i, { 'x' } }, 'Type check failed in assignment to $i; expected Int but got Str ("x")',
        'a value of another type';
    refused { cas $i, 1, 'x' }, 'Type check failed in assignment to $i; expected Int but got Str ("x")',
        'and in the form with three arguments';
}

sub captured(&act) { my Int $z = 1; act(-> &f { cas $z, &f }); $z.raku }
is captured({ $_({ Nil }) }), 'Int', 'Nil to a captured typed variable';
refused { captured({ $_({ 'x' }) }) },
    'Type check failed in assignment to $z; expected Int but got Str ("x")',
    'a value of another type to a captured variable';

{
    my Int @a = 1, 2; cas @a[0], { Nil }; is @a[0].raku, 'Int', 'Nil resets an element of a typed array';
    my @u = 1, 2; cas @u[0], 1, Nil; is @u[0].raku, 'Any', 'an element of an untyped array';
    my @d is default(9) = 1, 2; cas @d[0], { Nil }; is @d[0], 9, '`is default` of the array';
    my %h = a => 2; cas %h<a>, { Nil }; is %h<a>.raku, 'Any', 'an element of a hash';
    refused { cas @a[1], { 'x' } }, 'Type check failed for an element of @a; expected Int but got Str ("x")',
        'an element of another type';
    refused { cas @a[1], 2, 'x' }, 'Type check failed for an element of @a; expected Int but got Str ("x")',
        'and in the form with three arguments';
}
