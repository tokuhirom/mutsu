use Test;

# A block whose signature is written out (`-> $x { }`) has no room for a
# placeholder parameter, whatever statement the block belongs to. Rakudo
# refuses the program while it compiles it.

plan 4;

sub refused(Str $code, Str $placeholder) {
    my $class = 'compiled';
    try {
        EVAL "sub \{ $code }";
        CATCH {
            default {
                # Rakudo reports a second sorrow beside this one.
                my $error = $_ ~~ X::Comp::Group ?? .sorrows[0] !! $_;
                $class = $error.^name ~ ' ' ~ $error.placeholder;
            }
        }
    }
    $class.=subst(/^ .* 'X::Signature::Placeholder' \S*/, 'X::Signature::Placeholder');
    is $class, "X::Signature::Placeholder $placeholder", "refused: $code";
}

subtest 'the implicit slurpy' => {
    my @statements =
        'if 5 -> $x { @_ }',
        'unless 0 -> $x { @_ }',
        'if 5 { 1 } else -> $x { @_ }',
        'if 0 { 1 } elsif 5 -> $x { @_ }',
        'with 5 -> $x { @_ }',
        'without Any -> $x { @_ }',
        'with Any { 1 } else -> $x { @_ }',
        'given 5 -> $x { @_ }',
        'while 5 -> $x { @_ }',
        'for 5 -> $x { @_ }',
        'repeat until 1 -> $x { @_ }';
    plan +@statements;
    refused($_, '@_') for @statements;
}

subtest 'a positional or named placeholder' => {
    my @statements =
        ('if 5 -> $x { $^a }', '$^a'),
        ('if 5 -> $x { $:a }', '$:a'),
        ('if 0 { 1 } else -> $x { $^a }', '$^a'),
        ('without Any -> $x { $^a }', '$^a'),
        ('given 5 -> $x { $^a }', '$^a'),
        ('for 5 -> $x { $^a }', '$^a'),
        ('for 5 -> { $^a }', '$^a'),
        ('repeat -> $x { $^a } until 1', '$^a');
    plan +@statements;
    refused(.[0], .[1]) for @statements;
}

subtest 'a slurpy that is a variable already' => {
    plan 9;
    given [5] -> @_ { is-deeply @_, [5], 'the parameter of given' }
    while [5] -> @_ { is-deeply @_, [5], 'the parameter of while'; last }
    sub read-before { my $n = @_; given 5 -> $x { @_.List } }
    is-deeply read-before(1, 2), (1, 2), 'one the routine has read before';
    sub declared(*@_) { my $r; while 5 -> $x { $r = @_.List; last }; $r }
    is-deeply declared(1, 2), (1, 2), 'one the routine declares';
    class C { method m { given 5 -> $x { %_<z> } } }
    is C.m(:z(3)), 3, 'the %_ of a method';
    is (if 5 -> $x { { $^a + $x }(2) }), 7, 'a nested block takes its own placeholder';
    sub in-condition { my $r; while @_ -> $x { $r = $x.List; last }; $r }
    is-deeply in-condition(1, 2), (1, 2), 'one read in the condition of while';
    sub in-until { my $r; until !@_ -> $x { $r = $x; last }; $r }
    is-deeply in-until(1, 2), False, 'one read in the condition of until';
    is { my $r; while $^a -> $x { $r = $x; last }; $r }(3), 3,
        'a placeholder in the condition of while';
}

subtest 'nothing of the program runs first' => {
    plan 2;
    for 'given 5 -> $x { @_ }', '@_' -> $code {
        my $proc = run $*EXECUTABLE, '-e', "say 'ran'; my \$r = $code", :out, :err;
        is $proc.out.slurp(:close), '', "no output before: $code";
        $proc.err.slurp(:close);
    }
}
