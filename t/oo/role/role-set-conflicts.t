use Test;

# The roles of one composition -- `class C does A does B`, `but (A, B)`,
# `.^mixin(A, B)` -- form one type, so what two of them declare is an error
# rather than the later one winning silently (#23160).

plan 65;

role MA { method m { 1 } }
role MB { method m { 2 } }
role N  { method n { 'n' } }
role S  { method m { ... } }
role MM { multi method m(Int $x) { 3 } }
role MM2 { multi method m(Int $y) { 4 } }
role MS { multi method m(Str $x) { 5 } }
role AX { has $.x = 1 }
role BX { has $.x = 2 }
class C { }

# Methods, on values, objects, type objects and `.^mixin`
throws-like { 5 but (MA, MB) }, X::Role::Unresolved::Method,
    message => /"Method 'm' must be resolved by class Int+\{MA,MB} because it exists in multiple roles (MB, MA)"/,
    'but (A, B) with one method in both';
throws-like { 5 but (MA, N, MB) }, X::Role::Unresolved::Method,
    message => /'Int+{MA,N,MB}'/, 'the type name lists every member';
throws-like { "a" but (MA, "x", MB) }, X::Role::Unresolved::Method, 'a value among the roles';
throws-like { C.new but (MA, MB) }, X::Role::Unresolved::Method,
    message => /'C+{MA,MB}'/, 'on an object';
throws-like { my $c = C.new; $c does (MA, MB) }, X::Role::Unresolved::Method,
    message => /'C+{MA,MB}'/, 'does (A, B)';
throws-like { Int but (MA, MB) }, X::Role::Unresolved::Method, 'on a type object';
throws-like { C but (MA, MB) }, X::Role::Unresolved::Method, 'on a class';
throws-like { 5.^mixin(MA, MB) }, X::Role::Unresolved::Method, '.^mixin(A, B)';
is ((5 but MA) but MB).m, 2, 'two applications: the later one wins';
is (5 but (MA, N)).m, 1, 'no conflict: first role';
is (5 but (MA, N)).n, 'n', 'no conflict: second role';
is (5 but (MA, MA)).m, 1, 'one role twice is no conflict';

role Base { method m { 'base' } }
role D1 does Base { }
role D2 does Base { }
is (5 but (D1, D2)).m, 'base', 'a method both got from one role is no conflict';
role Over does MA { method m { 'over' } }
throws-like { 5 but (MA, Over) }, X::Role::Unresolved::Method,
    message => /'(Over, MA)'/, 'a role and a role overriding its method';

role Both does MA does MB { }
throws-like { 5 but Both }, X::Role::Unresolved::Method,
    message => /'(MA, MB)'/, 'a role composing both conflicts when it is mixed in';
throws-like { Both.new }, X::Role::Unresolved::Method, '... and when it is punned';

role Sub1 { submethod m { 1 } }
role Sub2 { submethod m { 2 } }
throws-like { 5 but (Sub1, Sub2) }, X::Role::Unresolved::Method, 'submethods conflict too';
role T1 { submethod TWEAK { } }
role T2 { submethod TWEAK { } }
throws-like { 5 but (T1, T2) }, X::Role::Unresolved::Method, 'TWEAK conflicts too';
role P1 { method !p { 1 } }
role P2 { method !p { 2 } }
throws-like { 5 but (P1, P2) }, X::Role::Unresolved::Method, 'private methods conflict too';

role Param[$n] { method m { $n } }
throws-like { 5 but (Param[1], Param[2]) }, X::Role::Unresolved::Method,
    message => /'Int+{Param[Int],Param[Int]}' .* '(Param, Param)'/,
    'one role with two arguments is two declarations';

# Values
throws-like { 5 but ("a", "b") }, X::Role::Unresolved::Method,
    message => /"Method 'Str' must be resolved by class Int+\{<anon|" \d+ ">,<anon|" \d+ ">}"/,
    'two strings';
throws-like { 5 but (1, 2) }, X::Role::Unresolved::Method, 'two integers';
role HasStr { method Str { 'role' } }
throws-like { 5 but (HasStr, "x") }, X::Role::Unresolved::Method, 'a role and a value';
like (5 but (True, "x")).^name, /^ 'Int+{<anon|' \d+ '>,<anon|' \d+ '>}' $/,
    'values of one list are one application';
like (C.new but (N, 3)).^name, /^ 'C+{N,<anon|' \d+ '>}' $/, 'a role and a value on an object';
is (5 but ("x",)).Str, 'x', 'a one-element list';
is (5 but (MA, 7)).Int, 7, 'the value of a mixed list';
is (5 but (MA, 7)).m, 1, 'the role of a mixed list';

# A list held in a variable, or written as `<a b>`, is a value
my @roles = MA, N;
like (5 but @roles).^name, /^ 'Int+{<anon|' \d+ '>}' $/, 'an array of roles mixes in a value';
is (5 but @roles).Array.elems, 2, '... its Array method';
like (5 but <a b>).^name, /^ 'Int+{<anon|' \d+ '>}' $/, 'a word list mixes in a value';
is (5 but <a b>).List.elems, 2, '... its List method';
{
    my $c = C.new;
    $c does @roles;
    like $c.^name, /^ 'C+{<anon|' \d+ '>}' $/, 'does @roles mixes in a value';
}
{
    my $c = C.new;
    $c does ("x", 3);
    is $c.Str, 'x', 'does with a list of values';
}
{
    my $c = C.new;
    $c does (MA, 3);
    is $c.m, 1, 'does with a role and a value';
}

# Multi candidates
throws-like { 5 but (MM, MM2) }, X::Role::Unresolved::Multi,
    message => /"Multi method 'm' with signature :(Int+\{MM,MM2} \$:: Int \$y, *%_)' must be resolved by class Int+\{MM,MM2}" .* '(MM2, MM)'/,
    'two candidates with one signature';
is (5 but (MM, MS)).m(1), 3, 'candidates that differ: first';
is (5 but (MM, MS)).m("a"), 5, 'candidates that differ: second';
throws-like { 5 but (MA, MM) }, X::AdHoc,
    message => /"Cannot have a multi candidate for 'm' when an only method is also in the package 'Int+\{MA,MM}'"/,
    'an only method and a multi';

# Stubs
is (5 but (S, MB)).m, 2, 'another role implements the stub';
is (5 but (MB, S)).m, 2, '... in either order';
role AM { has $.m = 3 }
is (5 but (S, AM)).m, 3, 'an accessor implements the stub';
throws-like { 5 but (S, N) }, X::AdHoc,
    message => /"Method 'm' must be implemented by Int+\{S,N} because it is required by roles: S."/,
    'an unimplemented stub names the mixin type';
throws-like { 5 but S }, X::AdHoc, message => /'Int+{S}'/, '... for one role too';
throws-like { C.new but S }, X::AdHoc, message => /'C+{S}'/, '... on an object';
role Str-stub { method Str { ... } }
is (5 but Str-stub).^name, 'Int+{Str-stub}', 'the value implements the stub';

# Attributes
throws-like { 5 but (AX, BX) }, X::Role::Attribute::Conflicts,
    message => /"Attribute '\$!x' conflicts in role '<anon|" \d+ ">' composition: declared in both 'BX' and 'AX'"/,
    'one attribute in two roles';
throws-like { C.new but (AX, BX) }, X::Role::Attribute::Conflicts, '... on an object';
role XY does AX does BX { }
throws-like { XY.new }, X::Role::Attribute::Conflicts,
    message => /"in role 'XY' composition: declared in both 'AX' and 'BX'"/,
    'a role composing both fails once it is used';
role FromX1 does AX { }
role FromX2 does AX { }
is (5 but (FromX1, FromX2)).x, 1, 'one attribute through two roles is no conflict';
role ArrX { has @!x }
role ScaX { has $!x }
lives-ok { 5 but (ArrX, ScaX) }, '$!x and @!x are two attributes';

# Classes
sub class-error($code, $type, $message, $desc) {
    try EVAL $code;
    ok $! ~~ $type && $!.message.contains($message), $desc
        or diag $! ?? $!.^name ~ ': ' ~ $!.message !! 'no error';
}
class-error 'class K1 does MA does MB { }', X::Role::Unresolved::Method,
    "Method 'm' must be resolved by class K1 because it exists in multiple roles (MB, MA)",
    'class: methods';
class-error 'class K2 does Sub1 does Sub2 { }', X::Role::Unresolved::Method,
    "Method 'm' must be resolved by class K2", 'class: submethods';
class-error 'class K3 does T1 does T2 { }', X::Role::Unresolved::Method,
    "Method 'TWEAK' must be resolved by class K3", 'class: TWEAK';
class-error 'class K4 does Param[1] does Param[2] { }', X::Role::Unresolved::Method,
    '(Param, Param)', 'class: one role with two arguments';
class-error 'class K5 does Both { }', X::Role::Unresolved::Method,
    '(MA, MB)', 'class: a role composing both';
class-error 'class K6 does MM does MM2 { }', X::Role::Unresolved::Multi,
    "Multi method 'm' with signature :(K6 \$:: Int \$y, *%_)' must be resolved by class K6 because it exists in multiple roles (MM2, MM)",
    'class: multi candidates';
class-error 'class K7 does MA does MM { }', X::Comp::AdHoc,
    "Cannot have a multi candidate for 'm' when an only method is also in the package 'K7'",
    'class: an only method and a multi';
class-error 'class K8 does MM { method m { 0 } }', X::Comp::AdHoc,
    "Cannot have a multi candidate for 'm'", 'class: its own only method and a multi from a role';
class-error 'class K9 does AX does BX { }', X::Role::Attribute::Conflicts,
    "declared in both 'BX' and 'AX'", 'class: attributes';
class-error 'class K10 { also does AX; also does BX }', X::Role::Attribute::Conflicts,
    "declared in both 'BX' and 'AX'", 'class: attributes of `also does`';
is EVAL('class K11 does MA does MB { method m { 9 } }; K11.new.m'), 9, 'class: its own method resolves';
is EVAL('class K12 does T1 does T2 { submethod TWEAK { } }; K12.new.^name'), 'K12',
    'class: its own submethod resolves';
is EVAL('class K13 does FromX1 does FromX2 { }; K13.new.x'), 1, 'class: one attribute through two roles';
is EVAL('class K14 does Both { method m { 8 } }; K14.new.m'), 8, 'class: resolves a nested conflict';
