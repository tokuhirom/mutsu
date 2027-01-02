use Test;

# https://github.com/tokuhirom/mutsu/issues/23442
# `:=` to a name that a signature, or its own declaration, has bound for good
# is refused at compile time.

plan 72;

sub refused($code, $target, $why, $desc) {
    throws-like $code, X::Bind::Rebind, target => $target, message => $why, $desc;
}
my $sig = /'bound in a signature'/;
refused 'sub f($p) { $p := 4 }',             '$p', $sig, 'a scalar parameter';
refused 'sub f(@p) { @p := [4] }',           '@p', $sig, 'an array parameter';
refused 'sub f(%p) { %p := {} }',            '%p', $sig, 'a hash parameter';
refused 'sub f(*@p) { @p := [4] }',          '@p', $sig, 'a slurpy';
refused 'sub f(:p($q)) { $q := 4 }',         '$q', $sig, 'a renamed named parameter';
refused 'sub f($p is raw) { $p := 4 }',      '$p', $sig, 'an is raw parameter';
refused 'sub f(($a, $b)) { $b := 4 }',       '$b', $sig, 'a parameter of a sub-signature';
refused 'sub f($_) { $_ := 4 }',             '$_', $sig, '$_ in a signature';
refused 'for 1 -> $p { $p := 4 }',           '$p', $sig, 'a loop variable';
refused 'my &c = -> $p { $p := 4 }',         '$p', $sig, 'a pointy block';
refused 'if 1 -> $p { $p := 4 }',            '$p', $sig, 'an if with a parameter';
refused 'given 1 -> $p { $p := 4 }',         '$p', $sig, 'a given with a parameter';
refused 'class A { method m($p) { $p := 4 } }', '$p', $sig, 'a method';
refused 'my regex r($p) { { $p := 4 } a }',  '$p', $sig, 'a regex';
refused 'sub f($p) { if 1 { $p := 4 } }',    '$p', $sig, 'in a nested block';
refused 'sub f($p) { sub g { $p := 4 } }',   '$p', $sig, 'in a nested routine';
refused 'sub f($p) { my $x = ($p := 4) }',   '$p', $sig, 'in an expression';
refused 'sub f($p) { "{$p := 4}" }',         '$p', $sig, 'in a string';
refused 'sub f($p, $q = ($p := 4)) { }',     '$p', $sig, 'in a default';

my $term = /'terms cannot be rebound'/;
refused 'sub f(\p) { p := 4 }',      'p', $term, 'a sigilless parameter';
refused 'sub f(|c) { c := 4 }',      'c', $term, 'a capture';
refused 'my \p = 1; p := 4',         'p', $term, 'a sigilless variable';
refused 'constant p = 1; p := 4',    'p', $term, 'a constant';

my $code = /'Code items cannot be rebound'/;
refused 'sub g { 1 }; &g := { 2 }',         '&g', $code, 'a routine';
refused '&g := { 2 }; sub g { 1 }',         '&g', $code, 'a routine declared later';
refused 'proto g(|) { * }; &g := { 2 }',    '&g', $code, 'a proto';
refused 'sub f(&g) { &g := { 2 } }',        '&g', $code, 'a code parameter';

my $left = /'left-hand side'/;
throws-like '{ $^p := 4 }',                  X::Bind, message => $left, 'a placeholder';
throws-like 'sub f { @_ := [4] }',           X::Bind, message => $left, 'the implicit slurpy';
throws-like 'constant $c = 3; $c := 4',      X::Bind, message => $left, 'a constant with a sigil';
throws-like 'class A { method m { self := 4 } }', Exception, message => $left, 'self';

is (sub ($p is copy) { $p := 4; $p })(1), 4, 'an is copy parameter';
{ my $z = 1; is (sub ($p is rw) { $p := 4; $p })($z), 4, 'an is rw parameter' }
is (sub ($p) { my @r; if $p { my $p; $p := 4; @r.push: $p }; @r[0] })(1), 4, 'an inner variable of the name';
is do { my \t = 3; my $t = 1; $t := 5; $t + t }, 8, 'a variable beside a term of the name';
is do { my &g; &g := { 2 }; g() }, 2, 'a code variable';
{ sub g { 1 }; my $r = do { my &g; &g := { 2 }; g() }; is $r, 2, 'a code variable inside the scope of a routine' }
is do { my $a; my $b; :($a, $b) := \(1, 2); "$a $b" }, '1 2', 'a signature literal';
lives-ok { EVAL 'sub f($p) { :($p) := \(4) }' }, 'a signature literal naming a parameter';

# The sigil is part of the name a declaration makes writable.
throws-like { (sub ($p) { my @p := (1, 2); $p = 4 })(1) }, Exception, message => /readonly/,
    'binding @p leaves the parameter $p read-only';
throws-like { (sub ($p) { my %p := { a => 1 }; $p = 4 })(1) }, Exception, message => /readonly/,
    'binding %p leaves the parameter $p read-only';
throws-like 'constant $c = 1; my @c = 3; $c = 4', Exception, 'declaring @c leaves the constant $c alone';

# A block does not start a new `$_` for this rule.
refused 'sub f($_) { given 3 { $_ := 4 } }', '$_', $sig, 'an outer $_ parameter';

my $type = /'Types cannot be rebound'/;
refused 'class T { }; T := 3',         'T',    $type, 'a class';
refused 'class U { U := 3 }',          'U',    $type, 'a class inside itself';
refused 'class V::B { }; V::B := 3',   'V::B', $type, 'a class with a qualified name';
refused 'X::AdHoc := 3',              'X::AdHoc', $type, 'a core type with a qualified name';
refused 'module P::M { }; P::M := 3', 'P::M', $type, 'a module with a qualified name';
refused 'module P { constant B = 1 }; P::B := 3', 'P::B', $term, 'a constant of a package';
refused 'role R { }; R := 3',          'R',    $type, 'a role';
refused 'subset S of Int; S := 3',     'S',    $type, 'a subset';
refused 'module M { }; M := 3',        'M',    $type, 'a module';
refused 'enum E <a b>; E := 3',        'E',    $type, 'an enumeration';
refused 'Int := 3',                    'Int',  $type, 'a core type';
refused 'enum F <c d>; c := 3',        'c',    $term, 'an enumeration value';
refused 'my regex r { a }; &r := { 2 }', '&r', $code, 'a regex';
refused 'class W { my method m { 1 }; &m := { 2 } }', '&m', $code, 'a lexical method';

for '($a, $b) := (1, 2)', '($a) := 1', '$a + 1 := 3', '$a++ := 3', '"$a" := 3',
    '$a ?? $a !! $b := 3', '$<a> := 3', '$0 := 3', '$?FILE := 3', '$GLOBAL::o := 2',
    '$Foo::x := 2', '&say := { 2 }' -> $bind {
    throws-like 'my $a; my $b; ' ~ $bind, X::Bind, message => $left, $bind;
}

is do { my $x; $MY::x := 2; $x }, 2, 'a variable of a pseudo-package';
is do { my &say := { 3 }; &say := { 2 }; say() }, 2, 'a code variable named like a core routine';
my %h;
%h<x>:delete := 3;
pass 'an element with an adverb';
