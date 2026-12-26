use Test;

# A routine that uses `callframe` runs on the general call frame, which every
# call uses under MUTSU_CALL_FRAME=full. What it computes must not differ from
# the short form (#24382).

# An `is rw` parameter and the variable it was passed are one container, also
# for a body that reads the variable directly.
is do { my $a = 3; my sub f($x is rw) { callframe; $x = 9; $a }; f($a) },
    9, 'a write to an is rw parameter shows in the closed-over variable';
is do { my $a = 3; my sub f($x is rw) { callframe; my $r = $a; $x = 9; "$r $a" }; f($a) },
    '3 9', '... also after a read of it';
is do { my $a = 3; my sub f($x is raw) { callframe; $x = 9; $a }; f($a) },
    9, 'is raw';
is do { my $a = 3; my sub f(*@x is raw) { callframe; @x[0] = 9; $a }; f($a) },
    9, 'a raw slurpy';
is do { my $a = 3; my sub f(|c) { callframe; c[0] = 9; $a }; f($a) },
    9, 'a capture';
is do { my $a = 3; my sub f($x is rw, $n) { callframe; $n ?? f($x, $n - 1) !! ($x = 9); $a }; f($a, 200) },
    9, 'through a deep recursion';
is do { my $a = 3; my sub f($x is rw) { callframe; my $a = 5; $x = 9; "$a $x" }; my $r = f($a); "$r $a" },
    '5 9 9', 'a variable of the same name in the body stays its own';
ok do { my $a = 3; my sub f($x is rw) { callframe; $a =:= $x }; f($a) },
    '=:= of the two';
ok do { my $a = Int; my sub f(\x) { callframe; $a =:= x }; f($a) },
    '=:= with a sigilless parameter';
nok do { my $a = 3; my $b = 3; my sub f($x is rw) { callframe; $a =:= $x }; f($b) },
    '=:= of another variable with the same value';
nok do { my $a = 3; my sub f($x) { callframe; $a =:= $x }; f($a) },
    '=:= with a read-only parameter';

# A default does not see an outer variable named like the parameter it fills.
{
    my $own = 'outer';
    sub renamed(:o(:$own) = $own // 'undef') { callframe; $own }
    is renamed(), 'undef', 'a renamed named parameter';
    sub nested(:a(:b(:$own)) = $own // 'undef') { callframe; $own }
    is nested(), 'undef', 'renamed twice';
    sub nested-short(:a(:b(:$own)) = $own // 'undef') { $own }
    is nested-short(), 'undef', 'renamed twice, without callframe';
    my class A { method m(:o(:$own) = $own // 'undef') { callframe; $own } }
    is A.m, 'undef', 'in a method';
    my &block = -> :o(:$own) = $own // 'undef' { callframe; $own };
    is block(), 'undef', 'in a pointy block';
    is $own, 'outer', 'the outer variable is unchanged';

    my $d = 'outer';
    sub sibling($d, :d(:$dir) = $d) { callframe; $dir }
    is sibling(5), 5, 'the key of a rename hides no positional of its name';
}

# What refuses an element store into a read-only type object.
sub refusal(&code) {
    CATCH { default { return .^name } }
    code();
    'none'
}
{
    sub in-any(Any $s)      { callframe; $s[0] = 1 }
    sub in-mu(Mu $s)        { callframe; $s[0] = 1 }
    sub in-cool(Cool $s)    { callframe; $s[0] = 1 }
    sub in-cool-short(Cool $s) { $s[0] = 1 }
    sub in-any-u(Any:U $s)  { $s[0] = 1 }
    sub in-array(Array $s)  { $s[0] = 1 }
    sub in-hash(Hash $s)    { $s<a> = 1 }
    sub in-int(Int $s)      { callframe; $s[0] = 1 }
    sub in-str(Str $s)      { $s[0] = 1 }
    sub in-role-typed(Positional $s) { $s[0] = 1 }
    is refusal({ in-any(Any) }),          'X::AdHoc', 'Any';
    is refusal({ in-any(Int) }),          'X::AdHoc', 'Any given Int';
    is refusal({ in-mu(Int) }),           'X::AdHoc', 'Mu given Int';
    is refusal({ in-cool(Cool) }),        'X::AdHoc', 'Cool';
    is refusal({ in-cool-short(Int) }),   'X::AdHoc', 'Cool, without callframe';
    is refusal({ in-any-u(Any) }),        'X::AdHoc', 'Any:U';
    is refusal({ in-array(Array) }),      'X::AdHoc', 'Array';
    is refusal({ in-hash(Hash) }),        'X::AdHoc', 'Hash';
    is refusal({ in-int(Int) }),          'X::Assignment::RO', 'Int';
    is refusal({ in-str(Str) }),          'X::Assignment::RO', 'Str';
    is refusal({ in-role-typed(Positional) }), 'X::Assignment::RO', 'a role';
}

done-testing;
