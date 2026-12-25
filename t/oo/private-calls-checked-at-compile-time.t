use Test;

# Rakudo looks a private method up while it compiles the call, so a call that
# cannot be right is refused before any statement of the unit runs.

plan 43;

# The exception of a program that has to be refused, and whether it ran.
sub refused(Str $code, $type, Str $what, *%attributes) {
    my $*RAN = 0;
    my $error;
    {
        EVAL "\$*RAN = 1; $code";
        CATCH { default { $error = $_ } }
    }
    my $right = $error ~~ $type
        && all(%attributes.map({ $error."{.key}"() eqv .value }));
    ok $right && !$*RAN, $what
        or diag "ran: $*RAN, got: {$error.^name}: {$error.?message}";
}

# --- a name the class does not have ----------------------------------------

refused 'class NfA { method m { self!nope } }', X::Method::NotFound,
    'self!nope', :method<nope>, :typename<NfA>, :private;
refused 'class NfB { method m($o) { $o!nope } }', X::Method::NotFound,
    'a call on another object of the class', :method<nope>, :private;
refused 'class NfC { has $.x = self!init }', X::Method::NotFound,
    'the default of an attribute', :method<init>;
refused 'class NfD { sub f($o) { $o!nope } }', X::Method::NotFound,
    'a sub in a class', :method<nope>;
refused 'grammar NfE { token TOP { a { self!nope } } }', X::Method::NotFound,
    'a code block in a token', :typename<NfE>;
refused 'class NfF { method m { self!x = 3 }; has $.x is rw }', X::Method::NotFound,
    'an assignment to the call', :method<x>;
refused 'class NfG { has $!x; method m { self!x } }', X::Method::NotFound,
    'a private attribute is no private method';
refused 'class NfH { my method p { }; method m { self!p } }', X::Method::NotFound,
    'nor is a my method';
refused 'class NfI { method !p { } }; class NfJ is NfI { method m { self!p } }',
    X::Method::NotFound, 'a private method is not inherited', :typename<NfJ>;
refused 'class NfK { method !p { }; class In { method m($o) { $o!p } } }',
    X::Method::NotFound, 'a class in a class sees its own only', :typename<NfK::In>;
refused 'class NfL { method m { "{self!nope}" } }', X::Method::NotFound,
    'a call in a string';
refused 'class NfM { method m { self!nope: 3 } }', X::Method::NotFound,
    'a call with a colon';

# --- outside every class ---------------------------------------------------

sub program(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    $p.out.slurp(:close) => $p.err.slurp(:close)
}

for 'my $x = 1; $x!foo'            => 'the mainline',
    'sub f($x) { $x!foo }'         => 'a sub that is not called',
    'if 0 { 1!foo }'               => 'a block that does not run',
    'module M { sub f($x) { $x!foo } }' => 'a module' -> $case {
    my $got = program('say "ran"; ' ~ $case.key);
    is $got.key, '', "{$case.value}: nothing runs";
    like $got.value, /"Calling private method 'foo' must be fully qualified"/,
        "{$case.value}: the message";
}

{
    my $got = program 'say "ran"; class A { method !p { 1 } }; sub f { A.new!A::p }';
    is $got.key, '', 'a class that trusts nobody: nothing runs';
    like $got.value, /"does not trust" \s "the 'GLOBAL' package"/, 'the message';
}

# --- the message -----------------------------------------------------------

sub message(Str $code) {
    EVAL $code;
    CATCH { default { return .message } }
}

is message('class MsA { method !foo { }; method m { self!fooo } }'),
    "No such private method '!fooo' for invocant of type 'MsA'. Did you mean\n"
    ~ "any of these: '!foo', 'Bool'?", 'a private method of a similar name';
is message('class MsB { method foo { }; method m { self!foo } }'),
    "No such private method '!foo' for invocant of type 'MsB'. Found 'foo'\n"
    ~ "on type 'MsB'", 'a public method of the name';
is message('class MsC { method m { self!none } }'),
    "No such private method '!none' for invocant of type 'MsC'. Possible\n"
    ~ "causes are:\n"
    ~ "    - Found 'none' on type 'Any'\n"
    ~ "    - Did you mean any of these: 'note', 'one', 'clone', 'not'?\n"
    ~ "    - Perhaps a public method call must be used.", 'several tips';
is message('class MsD { method m { self!zzzzzzzzz } }'),
    "No such private method '!zzzzzzzzz' for invocant of type 'MsD'", 'no tip';
is message('class MsE { method !foo { }; method m($n) { self!"$n"() } }; MsE.new.m("fooo")'),
    "No such private method '!fooo' for invocant of type 'MsE'. Did you mean\n"
    ~ "any of these: '!foo', 'Bool'?", 'a name computed at run time';

# --- what is accepted ------------------------------------------------------

is EVAL('class OkA { method m { self!p }; method !p { 2 } }; OkA.new.m'), 2,
    'a private method declared later';
is EVAL('role OkR { method !p { 1 } }; class OkB does OkR { method m { self!p } }; OkB.new.m'), 1,
    'one that a role brings';
lives-ok { EVAL 'role OkS { method m { self!nope } }; class OkC does OkS { }' },
    'a role may call what the class has to supply';
lives-ok { EVAL 'class OkD { method m { self!"nope"() } }' }, 'a quoted name is looked up when called';
is EVAL('class OkE { ... }; class OkF { trusts OkE; method !p { 4 } }; class OkE { method m($o) { $o!OkF::p } }; OkE.new.m(OkF.new)'),
    4, 'a class that is trusted';
is EVAL('class OkG { method !p { 5 }; method m { EVAL q[self!p] } }; OkG.new.m'), 5,
    'an EVAL in a method is in the class';
is EVAL('grammar OkH { token TOP { a { $*V = self!p } }; method !p { 6 } }; my $*V; OkH.parse("a"); $*V'), 6,
    'a token calls a private method of its grammar';
is EVAL('class OkI { method !p { 7 }; sub f($o) { $o!p }; method m { f(self) } }; OkI.new.m'), 7,
    'a sub in the class calls it';
{
    sub postfix:<!zz>($n) { $n * 2 }
    is 4!zz, 8, 'a postfix operator that looks like a call';
}
is (1!== 2), True, 'a negated operator';

# In an EVAL the place of the call decides.
throws-like 'my $f!ao = "beh"', X::Method::Private::Unqualified, 'an EVAL of the mainline';
{
    my $ran = 0;
    try EVAL '$ran++; my $x = 1; $x!nope';
    ok $! ~~ X::Comp, '... is refused with a compile-time error';
    is $ran, 0, '... before it runs';
}
class InsideEval {
    method !hidden { 7 }
    method ask($code) { EVAL $code }
}
is InsideEval.ask('self!hidden'), 7, 'an EVAL in a method may call the private methods of the class';
is InsideEval.ask('my $x = InsideEval.new; $x!hidden'), 7, '... on another object as well';
class SubEval {
    method !hidden { 8 }
    sub ask($code) { EVAL $code }
    method from-sub($code) { ask $code }
}
is SubEval.from-sub('my $x = SubEval.new; $x!hidden'), 8, '... and one in a sub of the class body';
