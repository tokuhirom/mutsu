use Test;

# IO::CatHandle.new reads a lazy list of files.

plan 3;

my $file = $*TMPDIR.add("cat-lazy-{$*PID}");
LEAVE $file.unlink;
$file.spurt('abc');

my @files = $file, $file;
is IO::CatHandle.new(@files.lazy).slurp, 'abcabc', 'an array made lazy';
is IO::CatHandle.new(($file,).lazy).slurp, 'abc', 'a list made lazy';
is IO::CatHandle.new((^3).map({ $file }).lazy).slurp, 'abcabcabc', 'a lazy map';
