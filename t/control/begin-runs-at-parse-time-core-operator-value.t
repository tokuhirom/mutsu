use v6;
use Test;

# ADR-20166: a top-level `BEGIN` of the program that takes a core operator as
# a value (`&[==]`, `&infix:<cmp>`) runs at parse time. The Version::Raku
# shape adds core operators as methods of a unit class at BEGIN time. Every
# expectation is what rakudo prints.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
for (
    'BEGIN { my $f = &[==]; say $f(1, 1) }; 1 +;', "True\n",
        'a BEGIN taking &[==]',
    'BEGIN { say &infix:<cmp>(1, 2) }; 1 +;', "Less\n",
        'a BEGIN calling &infix:<cmp>',
    'class V is Version { }; BEGIN { V.^add_method: "==", &[==]; say V.new("1.2") == V.new("1.2") }; 1 +;',
        "True\n", 'a BEGIN adding a core operator as a method of a unit class',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what runs at parse time";
}

class VersionLike is Version { }
BEGIN {
    VersionLike.^add_method: 'cmp', &[cmp];
    VersionLike.^add_method: 'eqv', &[eqv];
}
is VersionLike.new('1.2').cmp(VersionLike.new('1.3')), Less, 'the unit sees the added operator method';

# A unit operator of that name is the unit's, not the core one.
sub infix:<===>($a, $b) { 'mine' }
my $got;
BEGIN { $got = &infix:<===>(1, 2) }
is $got, 'mine', 'an operator the unit declares is its own';
