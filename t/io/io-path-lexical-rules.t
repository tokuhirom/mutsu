use Test;

# `IO::Path` answers its lexical methods with its SPEC's rules (#23514).

my \Win = IO::Path::Win32;
my \Cyg = IO::Path::Cygwin;
my \QNX = IO::Path::QNX;

subtest 'a Unix path has only `/`' => {
    is '//'.IO.basename, '/', 'the basename of `//`';
    is 'C:/x'.IO.volume, '', 'a drive is no volume';
    is 'a\\b'.IO.basename, 'a\\b', '`\\` separates nothing';
    is 'a\\b'.IO.parent, '.', '... in parent';
    is 'a/b\\c'.IO.sibling('d'), 'a/d', '... in sibling';
    is 'x\\'.IO.cleanup, 'x\\', '... in cleanup';
}

subtest 'sibling' => {
    is '//.hidden/b'.IO.sibling('foo'), '//.hidden/foo', 'the leading `//` stays';
    is 'a'.IO.sibling(''), '.', 'an empty name';
    is '/'.IO.sibling('/'), '/', 'the root of the root';
    is Win.new('//server/share/b/a').sibling('c'), '//server/share/b\\c', 'Win32 keeps what was written';
    is Cyg.new('../d2\\foo').sibling('x'), '../d2/x', 'Cygwin writes `/`';
}

subtest 'add and child' => {
    is 'a'.IO.add(''), 'a', 'an empty child';
    is Cyg.new('C:\\').add('foo/bar'), 'C:/foo/bar', 'Cygwin writes `/`';
    is Cyg.new('\\a').child('b'), '/a/b', '... in child';
}

subtest 'parent' => {
    is Win.new('C:').parent, 'C:.', 'a bare drive';
    is Win.new('C:a').parent(2), 'C:..', 'above a drive-relative path';
    is Cyg.new('C:..').parent, 'C:../..', '`..` on a drive';
    throws-like { 'a'.IO.parent(-1) }, X::OutOfRange, 'a negative depth';
}

subtest 'absolute and relative' => {
    is 'a'.IO.absolute('b'), $*CWD.Str ~ '/b/a', 'a relative base starts at the current directory';
    is '/..'.IO.relative('/file.txt/b/x1'), '../../..', 'no `..` above the root';
    is '/'.IO.relative('/'), '/', 'the root from itself';
    is QNX.new('//node/a').absolute, '//node/a', 'QNX keeps the node name';
    is Win.new('/a', :CWD<C:\\w>).absolute, 'C:\\a', "a rooted path takes its CWD's volume";
    is Win.new('C:a/foo', :CWD</w>).relative('C:\\bar'), '\\w\\a\\foo', 'a drive-relative path on Win32';
    is Cyg.new('./a', :CWD</w>).relative('/w/b'), '../a', 'relative on Cygwin';
}

subtest 'extension' => {
    is 'foo'.IO.extension('bar'), 'foo.bar', 'a basename without one gets one';
    is 'foo'.IO.extension('bar', :joiner<_>), 'foo_bar', '... with the joiner';
    is 'foo'.IO.extension('bar', :parts(1)), 'foo', '... unless `:parts` asks for one';
    is 'foo.b/'.IO.extension('c'), 'foo.c', 'a trailing `/` does not count';
    is './foo.a'.IO.extension('b'), 'foo.b', 'the path is joined again';
    is 'a/..'.IO.extension('', :parts(2)), 'a/.', 'nothing left is `.`';
}

subtest 'raku, gist and IO' => {
    for 'a$b', '{1}', 'a@b[0]', 'a%b<x>', 'a&b()', 'a"b' -> $p {
        is $p.IO.raku.EVAL.Str, $p, "$p round-trips";
    }
    is 'a"b'.IO.gist, '"a"b".IO', 'gist shows the path as it is';
    is Win.new('x/y').gist, '"x/y".IO', '... on Win32 too';
}

subtest 'resolve' => {
    is Win.new('C:/foo/../bar').resolve, 'C:\\bar', 'a Win32 path';
    is Win.new('C:/foo').resolve.CWD, 'C:\\', '... and its CWD';
    is Win.new('/no-such/../bar').resolve, '\\bar', 'a rooted Win32 path';
    is Cyg.new('C:/foo/../bar').resolve, 'C:/bar', 'a Cygwin path';
}

subtest 'smartmatch' => {
    ok Cyg.new('/a/b') ~~ Cyg.new('\\a\\b'), 'Cygwin reads both separators';
    ok Win.new('C:/a') ~~ Win.new('c:\\a'), 'Win32 too';
    nok 'a\\b'.IO ~~ 'a/b'.IO, 'Unix does not';
}

subtest 'new' => {
    throws-like { IO::Path.new('foo', 'bar') }, X::Multi::NoMatch, 'two positional paths';
    is IO::Path.new(:volume<C:>, :dirname<d>, :basename<f>), 'd/f', 'Unix has no volume';
    is Win.new(:volume<C:>, :dirname<d>, :basename<f>), 'C:d\\f', 'Win32 joins its way';
    throws-like { "a\0b".IO }, X::IO::Null, message => /'null character (U+0000)'/, 'a NUL character';
}

subtest 'succ and pred' => {
    is '/a/b'.IO.succ, '/a/c', 'the path is incremented as a string';
    is 'a/b/'.IO.succ, 'a/b/', '... which must end in a letter or digit';
    is 'x/a9.txt'.IO.pred, 'x/a8.txt', '... before the first `.`';
    dies-ok { 'a'.IO.pred.Str }, 'below the first';
    is 'a/'.succ, 'a/', 'Str.succ has the same rule';
    is 'a-b!'.succ, 'a-b!', '... for any other character';
    is 'a۹'.succ, 'b۰', '... with the digits of every script';
    is 'Я'.succ, 'АА', '... and Cyrillic letters';
}

done-testing;
