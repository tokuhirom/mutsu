use Test;

plan 8;

for 'role R { method ^mm($o) { 5 } }',
    'role R[::T] { multi method ^mm { } }',
    'role R { submethod ^mm { } }',
    'unit role R; method ^mm { }',
    'my $r = role { method ^mm { } }' -> $code {
    throws-like $code, X::Comp::AdHoc, $code,
        message => /'add_meta_method' .* 'ParametricRoleHOW'/;
}

lives-ok { EVAL 'role R { my method ^mm { } }' }, 'a lexical method is outside the HOW';
lives-ok { EVAL 'role R { my class C { method ^mm { } } }' }, 'a nested class has its own HOW';
class C { method ^mm($o) { 5 } }
is C.^mm, 5, 'a class supports metamethods';
