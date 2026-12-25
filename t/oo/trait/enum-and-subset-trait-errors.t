use Test;

# Traits and roles of enums and subsets (#23411).

plan 5;

subtest 'a trait of a nameless enum' => {
    plan 4;
    my $program = q:to/END/;
        multi trait_mod:<is>(Mu:U $type, :$seen!) { say "[$type.^name()]" }
        my $e = enum :: is seen <u v>;
        say $e.raku;
        say v.value;
        END
    my $run = run($*EXECUTABLE, '-e', $program, :out, :err);
    my @lines = $run.out.slurp(:close).lines;
    $run.err.slurp(:close);
    is @lines[0], '[]', 'the trait gets the type, which has no name';
    like @lines[1], /'Map.new((:u(0),:v(1)))'/, 'the value of the declaration';
    is @lines[2], '1', 'the enum values are declared';
    is $run.exitcode, 0, 'the program ends well';
}

subtest 'a nameless enum composes a role' => {
    plan 2;
    my role Greets { method greet { "hi $.key" } }
    enum :: does Greets <hello bye>;
    is hello.greet, 'hi hello', 'a method of the role';
    is bye.value, 1, 'the value';
}

subtest 'an enum composes a role of the setting' => {
    plan 3;
    enum Places does Positional <here there>;
    ok here ~~ Positional, 'Positional';
    is there.value, 1, 'the value';
    enum Calls does Callable <ready later>;
    ok ready ~~ Callable, 'Callable';
}

subtest 'what is no role is refused' => {
    plan 4;
    throws-like 'enum A does Int <a b>', X::Composition::NotComposable, 'a class of the setting';
    throws-like 'class K { }; enum A does K <a b>', X::Composition::NotComposable, 'a class';
    throws-like 'enum A does Nope <a b>', X::InvalidType, 'an unknown name';
    throws-like 'enum A does Real <a b>', Exception, 'a role with a method an enum has',
        message => /'pred' .* 'Enumeration'/;
}

subtest 'an unknown trait stops the compilation' => {
    plan 6;
    my $reached = 0;
    for 'enum A is nosuch <a>', 'subset A of Int is nosuch', 'if 0 { subset A of Int is nosuch }' -> $code {
        throws-like $code, Exception, $code, message => /"'A' cannot inherit from 'nosuch'"/;
    }
    try EVAL '$reached = 1; sub f { enum A is nosuch <a> }';
    is $reached, 0, 'nothing ran';
    lives-ok { EVAL 'subset Old of Int is DEPRECATED; 1' }, 'is DEPRECATED on a subset';
    lives-ok { EVAL 'enum Older is DEPRECATED <o>; 1' }, 'is DEPRECATED on an enum';
}
