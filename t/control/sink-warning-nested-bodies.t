use v6;
use Test;

# "Useless use of ... in sink context" is reported for every body of a unit, not
# only for its mainline: all but the last statement of a routine, a closure or a
# package, and every statement of a body that has no value (#23398).

my @cases =
    # Routines, closures, packages.
    'sub f { 3; 4 }'                            => ['constant integer 3'],
    'my &c = -> $x { $x; 4 }'                   => ['$x'],
    'class C { method m { "a"; 4 } }'           => ['constant string "a"'],
    'role R { method m { 3; 4 } }'              => ['constant integer 3'],
    'sub f(--> Nil) { 3; 4 }'                   => ['constant integer 3', 'constant integer 4'],
    'my @r = (1, 2).map({ $_; 4 })'             => ['$_'],
    'sub f($x = { 42; 1 }) { }'                 => [],
    # The value of a routine may come out of a nested block.
    'sub f { if 1 { 3; 4 } else { 5; 6 } }'     => ['constant integer 3', 'constant integer 5'],
    'sub f { given 1 { when 1 { 3; 4 }; default { 5; 6 } } }'
                                                => ['constant integer 3', 'constant integer 5'],
    'sub f { for 1 { when 1 { 3; 4 } }; 6 }'    => ['constant integer 3', 'constant integer 4'],
    # Bodies without a value, and a sunk block's value.
    'my @g = gather { 3; take 4; 5 }'           => ['constant integer 3', 'constant integer 5'],
    'do { 3; 4 }; say 1'                        => ['constant integer 3', 'constant integer 4'],
    '-> { 3 }; say 1'                           => ['constant integer 3'],
    'sub { 3 }; say 1'                          => [],
    # A block that reads its own value to decide what to undo keeps it.
    'my $a; { let $a = 3; 4 }; say 1'           => [],
    'my $a; { temp $a = 3; 4 }; say 1'          => ['constant integer 4'],
    '{ KEEP { 3 }; 4 }; say 1'                  => ['constant integer 3'],
    # What is named, and how.
    'sub f { my $x; $x // "b"; 4 }'             => ['constant string "b"'],
    'my $x; $x = 1, \'b\', <c>; say 1'          => ["constant string 'b'", 'constant string <c>'],
    'my $v but True; say 1'                     => ['my $v but True'],
    '$(3; 4); say 1'                            => ['constant integer 3', '$(3; 4)'],
    'sub f { ""; 4 }'                           => [],
;

plan +@cases;

for @cases -> (:key($code), :value(@want)) {
    my $proc = run $*EXECUTABLE, '-c', '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    my @got = $proc.err.slurp(:close).lines
        .map({ m/'Useless use of ' (.*) ' in sink context'/ ?? ~$0 !! Empty });
    is-deeply @got.List, @want.List, $code;
}

# vim: expandtab shiftwidth=4
