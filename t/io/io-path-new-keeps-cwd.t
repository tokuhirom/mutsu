use Test;

# A path made by `IO::Path.new` without `:CWD` did not record the `$*CWD` it
# was made in, so it was not `eqv` to its own `.raku` (RakuLaws).

plan 5;

for IO::Path::Unix.new('/foo/bar'), IO::Path.new('x/y'), IO::Path::Win32.new('a') -> $path {
    ok EVAL($path.raku) eqv $path, "{$path.^name} round-trips";
}
ok IO::Path.new('/a') eqv '/a'.IO, 'the same as .IO';

my $made = IO::Path.new('x');
my $before = $*CWD.Str;
indir $*TMPDIR, {
    is $made.CWD, $before, 'a later $*CWD does not change it';
}
