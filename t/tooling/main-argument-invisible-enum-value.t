use Test;

# A command-line word becomes the enum value it names only when the program can
# write that name: a module's unexported enum value is not one (#24428, Red's
# `red fixture save second`).

plan 8;

my $dir = $*TMPDIR.add("mutsu-main-enum-{$*PID}-{1e6.rand.Int}");
$dir.mkdir;
sub remove(IO::Path $path) {
    if $path.d { remove($_) for $path.dir; $path.rmdir } else { $path.unlink }
}
LEAVE remove($dir);
$dir.add('MainEnum.rakumod').spurt: q:to/CODE/;
    unit module MainEnum;
    enum MainEnum::Part ( year => '%Y', second => '%S' );
    our enum Ours ( tue => '%T' );
    my enum Mine ( wed => '%W' );
    enum Shown is export ( mon => '%M' );
    CODE

sub word(Str $arg) {
    my $r = run $*EXECUTABLE, '-I', $dir.Str, '-e', q:to/CODE/, $arg, :out, :err;
        use MainEnum;
        enum Loc ( aa => '%a', bb => '%b' );
        my class Holder { enum In ( cc => '%c' ) }
        multi MAIN($name) { print $name.raku }
        CODE
    $r.out.slurp(:close) ~ $r.err.slurp(:close)
}

is word('second'), '"second"', "a value of a module's unexported qualified enum";
is word('tue'), '"tue"', "a value of a module's `our` enum";
is word('wed'), '"wed"', "a value of a module's `my` enum";
is word('cc'), '"cc"', 'a value of an enum inside a class';
is word('mon'), 'Shown::mon', 'a value of an exported enum';
is word('aa'), 'Loc::aa', "a value of the program's own enum";
is word('Loc::bb'), 'Loc::bb', 'its qualified name';
is word('Less'), 'Order::Less', 'a core value';
