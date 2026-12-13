use Test;

# #21335: a `my package` declared inside a method body is reachable by its
# short name there, whatever package the method's caller runs in, so the
# method can return it; outside, the value keeps its own stash and can be
# bound into GLOBAL with its routines reachable by name.
plan 7;

class C {
    method m { my package V { our sub hi { 'hi' } }; V }
    method name-of { my package W { }; W.^name }
}

my $p = C.m;
is $p.^name, 'C::V', 'the returned value is the lexical package';
is-deeply $p.WHO.keys.List, ('&hi',), 'its stash holds its own routine';
is $p.WHO<&hi>(), 'hi', 'the routine is callable through the stash';
is C.name-of, 'C::W', 'the short name resolves inside the method body';

GLOBAL::<V> := $p;
is-deeply ::('V').WHO.keys.List, ('&hi',), 'bound into GLOBAL, the stash is the same';
is ::('&V::hi')(), 'hi', 'and its routine is reachable by its qualified name';

sub f { my package S { our sub hi { 'from sub' } }; S }
is f().WHO<&hi>(), 'from sub', 'a sub body keeps working the same way';
