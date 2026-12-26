use v6;
use Test;

# Two enum values of one name in one scope: rakudo worries, and refuses a
# constant or a sigilless variable of that name (#24339).

plan 16;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    $out, $err
}
sub worries(Str $code, Str $names, Str $desc) {
    my ($out, $err) = run-code $code;
    subtest $desc => {
        plan 2;
        is $out, "1\n", 'the program runs';
        ok $err.contains("Redeclaration of symbol '$names'."), 'the worry';
    }
}
sub silent(Str $code, Str $desc) {
    is-deeply run-code($code), ("1\n", ''), $desc;
}

worries 'enum L <a a>; say 1', 'a', 'a name twice in one enum';
worries 'enum L <a b>; enum M <b c>; say 1', 'b', 'a name of an earlier enum';
worries 'enum L <a b>; enum M <b a>; say 1', 'b and a', 'several names in one worry';
worries 'my class a {}; enum L <a b>; say 1', 'a', 'the name of an earlier class';
worries 'class A { enum L <a a> }; say 1', 'a', 'in a class body';

silent 'enum L <a b>; { enum M <b c> }; say 1', 'an inner block is another scope';
silent 'module M { enum L <a b> }; enum K <a>; say 1', 'a module too';
silent 'sub a {}; enum L <a b>; say 1', 'a sub is another kind of name';
silent 'enum L <a>; my $a = 1; say 1', 'and so is a variable with a sigil';
silent 'enum L <Int b>; say 1', 'a core type is no redeclaration';
silent 'no worries; enum L <a a>; say 1', '`no worries` silences it';

for 'constant a = 1; enum L <a b>', 'enum L <a b>; constant a = 1',
    'my \a = 1; enum L <a>', 'enum L <a>; my \a = 1' -> $code {
    my ($out, $err) = run-code "$code; say 1";
    ok $out eq '' && $err.contains("===SORRY!===") && $err.contains("Redeclaration of symbol 'a'."),
        "refused: $code";
}
my ($out, $err) = run-code 'use fatal; enum L <a a>; say 1';
ok $out eq '' && $err.contains("Redeclaration of symbol 'a'."), 'an error under `use fatal`';
