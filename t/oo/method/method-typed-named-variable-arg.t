use Test;

# A typed named parameter given a variable (`:$flag`, `:flag($v)`) binds the
# value the variable holds, read-only, exactly as with a literal argument. The
# compiled method fast binder serves these calls (#15235); each case runs in a
# loop so the steady-state path is the one checked.

plan 9;

class T {
    method m(Bool :$v = True) { $v }
    method w(Bool :$v = True) { $v = True }
    method s(Str:D :$s) { $s.WHAT.^name ~ ':' ~ $s }
    method i(Int :$n) { $n }
    method k(Bool :$v = True) { -> { $v } }
    method var(Int :$n = 0) { $n.VAR.^name }
}

my $f = False;
is (^3).map({ T.m(:v($f)) }).join(','), 'False,False,False',
    'a Bool variable passed by name binds its value';

my $s = 'hi';
is (^3).map({ T.s(:$s) }).join(','), 'Str:hi,Str:hi,Str:hi',
    ':$s binds a Str:D parameter';

my $ok = 0;
for ^3 { $ok++ if (try T.w(:v($f))) === Nil && $! }
is $ok, 3, 'the bound parameter is read-only';
is $f, False, 'the caller variable is unchanged';

my $str = 'str';
my $failed = 0;
for ^3 { try T.i(:n($str)); $failed++ if $! ~~ X::TypeCheck::Binding::Parameter }
is $failed, 3, 'a variable holding the wrong type still fails the binding';

my $undef;
throws-like { T.s(:s($undef)) }, X::TypeCheck::Binding::Parameter,
    'an undefined variable fails a :D named parameter';

my $p := Proxy.new(FETCH => -> $ { 7 }, STORE => -> $, $ { });
is T.i(:n($p)), 7, 'a Proxy argument is fetched';

my @c;
for ^3 -> $i {
    my $b = so $i %% 2;
    @c.push: T.k(:v($b));
    $b = !$b;
}
is @c.map({ $_() }).join(','), 'True,False,True',
    'a closure over the parameter keeps the value passed, not the variable';

my $n = 3;
my @names;
for ^3 { $n++; @names.push: T.var(:$n) }
is @names.join(','), 'Int,Int,Int', 'the parameter holds a value, not the caller container';
