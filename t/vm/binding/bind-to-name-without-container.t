use Test;

# `:=` to a name that has no container of its own to replace is a compile-time
# error (#23413).

plan 15;

sub refused($code, $desc) {
    throws-like $code, X::Bind, $desc,
        message => 'Cannot use bind operator with this left-hand side';
}
sub rebind($code, $desc) { throws-like $code, X::Bind::Rebind, $desc }

refused 'constant $x = 3; $x := 4', 'a constant';
refused 'constant @x = 1, 2; @x := [3]', 'an `@` constant';
refused 'constant %x = a => 1; %x := {}', 'a `%` constant';
refused 'constant $x = 3; { $x := 4 }', 'a constant of an outer scope';
refused 'my &c = { $^a := 3 }', 'a placeholder';
refused 'my &c = { $:a := 3 }', 'a named placeholder';
refused 'sub f { @_ := (1, 2) }', 'the implicit `@_`';
refused 'sub f { %_ := {} }', 'the implicit `%_`';
refused 'my int $x = 1; $x := 9', 'a native variable';
rebind 'constant X = 3; X := 4', 'a constant without a sigil';
rebind 'sub f(int $x is copy) { $x := 9 }', 'a native `is copy` parameter';

constant $c = 3;
{ my $c = 4; $c := 5; is $c, 5, 'a variable that hides a constant' }
sub hides($c is copy) { $c := 5; $c }
is hides(1), 5, 'a parameter that hides one';
sub own { my @_ := (1, 2); @_.elems }
is own(), 2, 'a declared `@_`';
my $alias := $c;
is $alias, 3, 'a constant as the source';
