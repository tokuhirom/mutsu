use Test;

# #20060: rakudo compiles an undeclared bareword term (`Foo`, `Foo.new`) as a
# call of a routine of that name, so it reports it as an undeclared routine, in
# one list with the unit's undeclared routine calls, at compile time.
# Expectations are rakudo 2026.11's.

plan 16;

sub eval-error(Str:D $code) {
    try EVAL $code;
    $!
}

{
    my $e = eval-error 'Foo.new';
    isa-ok $e, X::Undeclared::Symbols, 'an undeclared invocant';
    is $e.message.chomp, "Undeclared routine:\n    Foo used at line 1", '... is an undeclared routine';
    ok $e.is-compile-time, '... found at compile time';
    ok $e.gist.starts-with('===SORRY!=== Error while compiling'), '... with a compile-time gist';
}

is eval-error('my $x = Zork').message.chomp, "Undeclared routine:\n    Zork used at line 1",
    'an undeclared term';
is eval-error('Foo; zyzzyx()').message.chomp,
    "Undeclared routines:\n    Foo used at line 1\n    zyzzyx used at line 1",
    'a term and a call share one list';
is eval-error('Foo; Bar').message.chomp,
    "Undeclared routines:\n    Bar used at line 1\n    Foo used at line 1",
    'several terms, sorted by name';
is eval-error("say 1;\nsay Zork").message.chomp, "Undeclared routine:\n    Zork used at line 2",
    'the line of the use';
is eval-error('my Array[Numerix] $x').message.chomp,
    "Undeclared routine:\n    Numerix used at line 1", 'an undeclared type argument';
is eval-error("say 1;\nsay &?ROUTINE").message.chomp,
    "Undeclared routine:\n    ROUTINE used at line 2", '&?ROUTINE outside a routine';

# The program's own unit.
sub run-snippet(Str:D $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

is run-snippet('Foo.new'),
    "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    Foo used at line 1\n\n",
    'the mainline reports a term as a routine';
is run-snippet('say Strr; foo()'),
    "===SORRY!=== Error while compiling -e\nUndeclared routines:\n    Strr used at line 1\n    foo used at line 1\n\n",
    '... in one list with the calls';
is run-snippet('Foo; Bar'),
    "===SORRY!=== Error while compiling -e\nUndeclared routines:\n    Bar used at line 1\n    Foo used at line 1\n\n",
    '... every term, not just the first';
is run-snippet("say Foo;\nFoo.new"),
    "===SORRY!=== Error while compiling -e\nUndeclared routine:\n    Foo used at line 2\n\n",
    '... a term used twice at its last use';
like run-snippet('sub foo is export(WTF) {}'), /'Undeclared routine:' \s+ '&WTF used at line -1'/,
    'a bare word in an export trait';

# Declared names stay quiet.
is run-snippet('class Foo { }; say Foo.new.^name'), '', 'a declared class is not reported';
