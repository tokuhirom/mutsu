use Test;

plan 14;

# A TRIR routine whose return type names nothing an activation binds and no
# lexical type is checked through the chunk's return-spec cache on the way
# out (ADR-21102 §2.5). Each case loops so the routine runs as TRIR.

class Foo { }
class Bar is Foo { }
subset Pos of Int where * > 0;

sub walk($n --> Foo) { $n == 0 ?? Foo.new !! walk($n - 1) }
is (walk(3).^name for ^3).join(','), 'Foo,Foo,Foo',
    'a recursive typed routine passes through its inner calls';

sub walk-bad($n --> Foo) { $n == 0 ?? 42 !! walk-bad($n - 1) }
for ^2 {
    throws-like { walk-bad(3) }, X::TypeCheck::Return,
        'a mismatch at the bottom of the recursion fails';
}

sub pick($x --> Foo) { $x ?? Bar.new !! Foo }
is (pick($_ % 2).^name for ^4).join(','), 'Foo,Bar,Foo,Bar',
    'an instance and a type object alternate';

sub pos($x --> Pos) { $x }
is (pos($_) for 1..3).join(','), '1,2,3', 'a subset passes';
for ^2 {
    throws-like { pos(-1) }, X::TypeCheck::Return, 'a subset mismatch fails';
}

sub ints($n --> Array[Int]) { my Int @a = ^$n; @a }
is (ints(2).elems for ^3).join(','), '2,2,2', 'a parameterized type passes';

sub nil-or($x --> Foo) { $x ?? Foo.new !! Nil }
ok (nil-or(0) for ^3).all === Nil, 'Nil passes';

sub fails($x --> Foo) { fail "no $x" }
ok (fails(1) for ^3).all ~~ Failure, 'a Failure passes';

# A registry write between calls refreshes the cached resolution.
is (walk(1).^name for ^2).join(','), 'Foo,Foo', 'before a registry write';
EVAL 'class Late { }';
is (walk(1).^name for ^2).join(','), 'Foo,Foo', 'after a registry write';

# A lexical class keeps the general check (not admitted to the TRIR cache).
my class Lex { }
sub lex($x --> Lex) { $x }
is (lex(Lex.new).^name for ^3).join(','), 'Lex,Lex,Lex', 'a lexical class return type passes';
throws-like { lex(42) }, X::TypeCheck::Return, 'a lexical class mismatch fails';
