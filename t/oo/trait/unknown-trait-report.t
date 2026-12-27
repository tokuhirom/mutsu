use Test;

# What the error of a trait that nothing takes says, and where it points
# (#23411). The expectations are those of rakudo 2026.12.

plan 25;

sub report(Str $code) {
    try EVAL $code;
    ($!.gist // '')
}
sub points(Str $code, Str $at, Str $about = '') {
    ok report($code).contains($at), "{$about || $code}: the place";
}

my $routine = report 'sub f is nosuch { }';
ok $routine.contains("Can't use unknown trait 'is' -> 'nosuch' in sub declaration."),
    'the message for a sub';
ok $routine.contains('expecting any of:'), 'it lists what a sub takes';
ok $routine.contains('rw raw default DEPRECATED inlinable onlystar export leading_docs'),
    'as rakudo wraps it';
ok report('class A { has $.x is nosuch }')
    ~~ /'expecting any of:' \s+ rw \s+ readonly \s+ box_target \s+ leading_docs/,
    'what an attribute takes';
ok report('sub f($x is nosuch) { }')
    ~~ /'expecting any of:' \s+ rw \s+ readonly \s+ copy \s+ raw \s+ required \s+ item/,
    'what a parameter takes';
nok report('my $x is nosuch').contains('expecting any of'), 'a variable has no list';

# A trait that a module brings.
for <native NativeCall symbol NativeCall cpp-const NativeCall> -> $trait, $module {
    ok report("sub f is $trait \{ }").contains("Did you forget 'use $module'?"),
        "is $trait names $module";
}
ok report('sub f($x is encoded) { }').contains("Did you forget 'use NativeCall'?"),
    'is encoded on a parameter needs NativeCall';
ok report('my $x is cached').contains("Did you forget 'use experimental :cached'?"),
    'is cached on a variable';
ok report('sub f is native { }').contains("or did you forget to 'use NativeCall'?"),
    'is native says it twice';

# The place.
points 'multi f is nosuch { }', 'multi <HERE>f is nosuch';
points 'proto f is nosuch {*}', 'proto <HERE>f is nosuch';
points 'grammar G { token a is nosuch { a } }', 'token <HERE>a is nosuch';
points 'my ($x is nosuch)', 'my (<HERE>$x is nosuch)';
points 'sub f { 1; also is nosuch; }', 'sub f { 1; <HERE>also is nosuch; }';
points 'sub f { if 1 { also is nosuch } }', 'if 1 { <HERE>also is nosuch }';
points 'class A { method m { also is nosuch } }', 'method m { <HERE>also is nosuch }';
points 'my $x will nosuch { }', 'my <HERE>$x will nosuch';
points 'sub f is cached { }', 'sub <HERE>f is cached';

# The exception.
try EVAL 'class A { has $.x is nosuch }';
isa-ok $!, X::Comp::Trait::Unknown;
is $!.highexpect.join(','), 'rw,readonly,box_target,leading_docs,trailing_docs', '.highexpect';
try EVAL 'my $x will nosuch { }';
is ($!.type, $!.subtype).join(' '), 'will nosuch', 'an unknown will trait has the type';
nok $!.filename.contains('/'), 'the unit is named without its folder';
