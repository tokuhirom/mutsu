use Test;

# `move` copies and deletes, so it writes through links and refuses directories
# (the review of #25714); `chdir` takes `..` off the path it was given.

plan 32;

my $dir = $*TMPDIR.add("mutsu-move-chdir-$*PID");
mkdir $dir;
my $start = $*CWD;

sub fresh() {
    chdir $start;
    run 'rm', '-rf', $dir.Str;
    mkdir $dir.add('d/inner');
    chdir $dir.Str;
    spurt 'f', 'F';
    spurt 'g', 'G';
    symlink 'd', 'to-d', :!absolute;
    symlink 'g', 'to-g', :!absolute;
}

for 'to-d/', 'to-d', 'd' -> $to {
    fresh;
    my $moved = move 'f', $to;
    isa-ok $moved, Failure, "move to $to is refused";
    like $moved.exception.message, /'illegal operation on a directory'/, '... with the reason';
    is slurp('f'), 'F', '... and the file is still there';
}
ok 'to-d'.IO.l, 'the link to the directory is still one';

fresh;
ok move('f', 'to-g'), 'move to a link to a file';
is slurp('g'), 'F', '... writes the file behind it';
ok 'to-g'.IO.l, '... and the link stays';
nok 'f'.IO.e, '... and the source is gone';

fresh;
nok move('d', 'e'), 'a directory is not moved';
ok move('to-g', 'new'), 'a link is';
nok 'new'.IO.l, '... as a file';
is slurp('new'), 'G', '... with the contents';

fresh;
ok copy('to-g', 'g'), 'a copy of a link onto its file';
is slurp('g'), 'G', '... changes nothing';

chdir 'to-d';
is $*CWD.Str, "$dir/to-d", '$*CWD keeps a link';
chdir '..';
is $*CWD.Str, $dir.Str, '... so ".." goes back to where the link is';

for "d/", "./", "$dir/d/", "to-d//inner/" -> $to {
    chdir $dir.Str;
    chdir $to;
    my $there = $*CWD;
    chdir '..';
    is $*CWD.absolute, $there.parent.absolute, "chdir '..' after chdir '$to' goes one up";
}
chdir $dir.Str;

is (chdir './no//x').exception.message,
    "Failed to change the working directory to '$dir/no//x': does not exist",
    'the error names the path without its "."';

is $dir.chdir('d').Str, "$dir/d", 'IO::Path.chdir';
is $dir.chdir('no').exception.os-error, 'does not exist', '... to a directory that is not there';

# Rakudo loses the file here: it copies it onto itself and deletes it.
for 'd/../f', "../{$dir.basename}/f" -> $same {
    fresh;
    if $*RAKU.compiler.name eq 'rakudo' {
        skip 'rakudo deletes the file';
        next;
    }
    move 'f', $same;
    is slurp('f'), 'F', "a move to the same file, written $same, keeps it";
}

fresh;
ok (move 'f', 'd/../g'), 'a move to another file by a path with ".."';

chdir $start;
run 'rm', '-rf', $dir.Str;
