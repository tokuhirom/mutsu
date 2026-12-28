use v6;
use Test;

# The argument of `is repr`, of `is DEPRECATED` and of a role that a class
# does runs while the declaration compiles (#25235).

plan 17;

sub report($code) {
    run($*EXECUTABLE, '-e', $code, :err).err.slurp(:close).lines.grep(*.chars).join('|')
}

for 'class A is repr(die "boom") { }',
    'role A is repr(die "boom") { }',
    'class A is DEPRECATED(die "boom") { }' {
    is report($_), '===SORRY!===|boom', $_;
}
is report('class A { has $.a is DEPRECATED(die "boom") }'),
    '===SORRY!=== Error while compiling -e|boom|at -e:1|------> class A { has <HERE>$.a is DEPRECATED(die "boom") }',
    'is DEPRECATED on an attribute';

{
    class Folded is repr("P6" ~ "opaque") { }
    is Folded.REPR, 'P6opaque', 'a representation that is put together';
    class Pointer is repr("CPoin" ~ "ter") { }
    is Pointer.REPR, 'CPointer', '... also another one';
}
is (class :: is repr("CPoin" ~ "ter") { }).REPR, 'CPointer', '... on an anonymous class';
is report('say (class :: is repr(die "boom") { }).REPR'), '===SORRY!===|boom', '... that dies there';
like report('class A is repr("Foo" ~ "x") { }'), /'Lookup by name of unknown REPR: Foox'/,
    '... which has to exist';

for 'class C does ', 'class C { also does ' {
    my $end = .contains('also') ?? ' }' !! ' { }';
    my $error = report('role R[$x] { }; ' ~ $_ ~ 'R[die "boom"]' ~ $end);
    like $error, /'boom|at -e:1|'/, "$_ R[die]";
    like $error, /'does <HERE>R[die "boom"]'/, '... names the role';
}

sub warned($code) {
    run($*EXECUTABLE, '-e', $code, :out, :err).err.slurp(:close).contains('deprecated code')
}
nok warned('class C { has $.a is DEPRECATED("") }; C.new.a'), 'an empty reason deprecates nothing';
nok warned('class C { has $.a is DEPRECATED() }; C.new.a'), '... nor does an empty list';
ok warned('class C { has $.a is DEPRECATED }; C.new.a'), 'no argument at all does';
ok warned('class C { has $.a is DEPRECATED("a" ~ "b") }; C.new.a'), 'as does a reason put together';
