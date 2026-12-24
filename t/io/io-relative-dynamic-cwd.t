use Test;

# A `$*CWD` that is itself relative is joined to a path once.
plan 6;

my $dir = "tmp-relative-cwd-$*PID";
mkdir "$dir/sub";
"$dir/sub/f".IO.spurt: 'text';
END {
    unlink "$dir/sub/f";
    rmdir "$dir/sub";
    rmdir $dir;
}
{
    my $*CWD = $dir;
    ok 'sub/f'.IO.e, 'a file below a relative $*CWD exists';
    is 'sub/f'.IO.slurp, 'text', 'and is read';
    ok 'sub'.IO.d, 'its directory is one';
    is 'sub'.IO.dir.elems, 1, 'and is listed';
    nok "$dir/sub/f".IO.e, 'the directory is not left out';
}
sub in-dir { temp $*CWD = $dir.IO; my $r = 'sub/f'.IO.slurp; $r }
is in-dir(), 'text', 'temp $*CWD = a relative path';
