use Test;

# `-c` stops before the mainline but the unit's types are declared, as in
# rakudo, so CHECK-time code (static::CLI's analysis) can look their methods up.

plan 7;

sub compile(Str $code) {
    my $proc = run $*EXECUTABLE, '-c', '-e', $code, :out, :err;
    $proc.exitcode => ($proc.out.slurp(:close) ~ $proc.err.slurp(:close)).chomp
}

my $check = 'CHECK { note "m: ", C.^find_method("m").defined }';
my $r = compile('class C { method m() { 1 } }; ' ~ $check ~ '; note "RAN"');
is $r.key, 0, '-c succeeds';
like $r.value, /'m: True'/, 'a class is declared when the CHECK phaser runs';
unlike $r.value, /RAN/, 'the mainline does not run';
$r = compile('role R { method m() { 1 } }; class C does R { }; ' ~ $check);
like $r.value, /'m: True'/, 'a role composed into a class is too';

# The compile installs the package symbol of a typed `our`, also under `-c`
# (#23893).
$r = compile('class C { our Int $t }; BEGIN note "t: ", $C::t.raku');
is $r.value.lines.sort.join('|'), 'Syntax OK|t: Int', 'a class with a typed our is declared at BEGIN time';
$r = compile('BEGIN { package P { our Int $t; note "t: ", $t.raku } }');
is $r.value.lines.sort.join('|'), 'Syntax OK|t: Int', 'a package inside a BEGIN block has its typed our';
$r = compile('if 0 { our Int $z }; CHECK note "z: ", OUR::<$z>.raku');
is $r.value.lines.sort.join('|'), 'Syntax OK|z: Int', 'an our of a block that never runs has its symbol';
