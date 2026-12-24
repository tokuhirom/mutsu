use Test;

# A parameter without `is rw`, `is copy` or `is raw` cannot be written, however
# the write is spelled and whichever statement binds the parameter.

my @writes =
    'assignment'            => '$x = "z"',
    'a list assignment'     => '($x, my $z) = 4, 5',
    's///'                  => '$x ~~ s/a/b/',
    'tr///'                 => '$x ~~ tr/a/b/',
    'a topic'               => 's/a/b/ given $x',
    'a loop topic'          => '$_ = 3 for $x',
    'a loop parameter'      => 'for $x -> $y is rw { $y = 3 }',
    'another name'          => 'my $z := $x; $z = 3',
    'an is rw argument'     => 'sub g($z is rw) { $z = 3 }; g($x)',
    'substr-rw'             => '$x.substr-rw(0, 1) = "z"',
    'temp'                  => 'temp $x = 3',
    'let'                   => 'let $x = 3',
    'a closure'             => 'my $c = { $x = 3 }; $c()',
    ;
my @binders =
    'sub'            => 'sub f($x) { BODY }; f("ab")',
    'pointy block'   => 'my $p = -> $x { BODY }; $p("ab")',
    'for'            => 'for "ab" -> $x { BODY }',
    'unpacking for'  => 'for (("ab", 2),) -> ($x, $y) { BODY }',
    'given'          => 'given "ab" -> $x { BODY }',
    'with'           => 'with "ab" -> $x { BODY }',
    'if'             => 'if "ab" -> $x { BODY }',
    'while'          => 'my @q = "ab"; while @q.shift -> $x { BODY }',
    ;
for @binders -> $binder {
    subtest "a parameter of $binder.key()" => {
        for @writes -> $write {
            my $code = $binder.value.subst('BODY', $write.value) ~ '; 1';
            dies-ok { EVAL $code }, "refuses $write.key()";
        }
    }
}
dies-ok { EVAL 'my $n = 0; repeat { } while 0; repeat while $n < 3 -> $x { $n++; $x = 9 }; 1' },
    'a parameter of repeat while';
dies-ok { EVAL 'my $n = 0; repeat until $n > 3 -> $x { $n++; $x = 9 }; 1' },
    'a parameter of repeat until';
dies-ok { EVAL 'if 0 { } else -> $x { $_ = 3 for $x }; 1' }, 'a parameter of else';
dies-ok { EVAL 'if 0 { } else -> $x { ($x, my $z) = 3, 4 }; 1' }, '... by a list assignment';

# `:=` is refused at compile time.
sub no-rebind($code, $target, $what) {
    throws-like $code, X::Bind::Rebind, $what, :$target;
}
no-rebind 'sub f($x) { $x := 9 }', '$x', ':= on a sub parameter';
no-rebind 'sub f(:$x) { $x := 9 }', '$x', '... a named one';
no-rebind 'sub f(@x) { @x := [1] }', '@x', '... an array one';
no-rebind 'sub f(*%x) { %x := {} }', '%x', '... a slurpy hash one';
no-rebind 'sub f(&x) { &x := {3} }', '&x', '... a code one';
no-rebind 'sub f(\x) { x := 9 }', 'x', '... a sigilless one';
no-rebind 'sub f(($x, $y)) { $y := 9 }', '$y', '... one in a sub-signature';
no-rebind 'sub f($x is raw) { $x := 9 }', '$x', '... an `is raw` one';
no-rebind 'sub f($x) { my $c = { $x := 9 } }', '$x', '... from a closure';
no-rebind 'sub f($x) { say ($x := 9) }', '$x', '... in an expression';
no-rebind 'class A { method m($x) { $x := 9 } }', '$x', '... of a method';
no-rebind 'my $c = -> $x { $x := 9 }', '$x', '... of a pointy block';
no-rebind 'for 1 -> $x { $x := 9 }', '$x', '... of for';
no-rebind 'for ((1, 2),) -> ($x, $y) { $x := 9 }', '$x', '... of an unpacking for';
no-rebind 'given 1 -> $x { $x := 9 }', '$x', '... of given';
no-rebind 'given [1] -> @x { @x := [2] }', '@x', '... an array one of given';
no-rebind 'with 1 -> $x { $x := 9 }', '$x', '... of with';
no-rebind 'if 1 -> $x { $x := 9 }', '$x', '... of if';
no-rebind 'if [1] -> @x { @x := [2] }', '@x', '... an array one of if';
no-rebind 'if 0 { } else -> $x { $x := 9 }', '$x', '... of else';
no-rebind 'while 1 -> $x { $x := 9; last }', '$x', '... of while';
no-rebind 'my \x = 3; x := 4', 'x', ':= on a sigilless declaration';

# What stays allowed.
sub copy($x is copy) { $x := 9; $x }
is copy(1), 9, 'an `is copy` parameter can be rebound';
my $source = 1;
sub rw($x is rw) { $x := 9; $x }
is rw($source), 9, 'an `is rw` one too';
is $source, 1, '... leaving the argument alone';
sub shadow($x) { { my $x = 1; $x := 2; return $x } }
is shadow(5), 2, 'a variable that shadows a parameter';
my $outer = 1;
sub same-name(\outer) { $outer := 7 }
same-name(1);
is $outer, 7, 'the scalar beside a sigilless parameter of its name';
for $source <-> $x { $x := 3; is $x, 3, 'a `<->` parameter' }
my &code = { 3 };
&code := { 4 };
is code(), 4, 'a code variable';

# Reading in the same forms works.
my @seen;
if "ab" -> $x { my $z := $x; @seen.push($z); @seen.push($_) for $x }
for ((1, 2), (3, 4)) -> ($x, $y) { @seen.push($_) for $x; @seen.push($y) }
my @queue = 5, 6;
while @queue.shift -> $x { my $z := $x; @seen.push($z); last unless @queue }
is @seen.join(' '), 'ab ab 1 2 3 4 5 6', 'a read through another name or a loop';
my $x = 1;
if 5 -> $x { my $z := $x }
for ((1, 2),) -> ($x, $y) { }
$x = 2;
is $x, 2, 'the outer variable of the same name stays writable';
my $value = do if 5 -> $x { my $z := $x; $z };
$x = 3;
is $x, 3, '... after an `if` that yields a value';
$value = do { my $x := 5; $x };
$x = 4;
is $x, 4, '... after a `do` block that binds the name';
$value = do given 5 -> $x { $x };
$x = 5;
is $x, 5, '... after a `do given`';
try { if 1 -> $x { my $z := $x; die } }
$x = 6;
is $x, 6, '... after an exception left the `if`';
try { my $x := 5; 7 }
is $x, 6, '... after a `try` that binds the name (read)';
$x = 7;
is $x, 7, '... after a `try` that binds the name';
{ my $x := 5; die; CATCH { default { is $x, 5, 'a CATCH sees the name its block binds' } } }
$x = 8;
is $x, 8, '... after a block with a CATCH';
try my $prefixed := 3;
is $prefixed, 3, 'a `try` without a block declares in the enclosing scope';

my @copied;
for (a => 1,) -> (:key($k) is copy, :$value) { $k = 5; @copied.push($k) }
is-deeply @copied, [5], 'the alias of a named sub-parameter that is copy stays writable';

done-testing;
