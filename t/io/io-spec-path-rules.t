use Test;

# The lexical rules of the four `IO::Spec` classes (#23514).

my \Unix = IO::Spec::Unix;
my \Win = IO::Spec::Win32;
my \Cyg = IO::Spec::Cygwin;
my \QNX = IO::Spec::QNX;

sub parts($p) { $p<volume>, $p<dirname>, $p<basename> }

subtest 'splitpath' => {
    is-deeply Unix.splitpath('..').List, ('', '', '..'), 'Unix: `..` is a file';
    is-deeply Unix.splitpath('a/..').List, ('', 'a/..', ''), 'Unix: a `..` below a directory is not';
    is-deeply Unix.splitpath('.', :nofile).List, ('', '.', ''), 'Unix: `:nofile` holds for `.`';
    is-deeply Cyg.splitpath('../d2\\d2\\foo').List, ('', '../d2/d2/', 'foo'), 'Cygwin reads `\\`';
    is-deeply Cyg.splitpath('C:/x').List, ('C:', '/', 'x'), 'Cygwin has drives';
    is-deeply Cyg.splitpath('//server/share/').List, ('//server/share', '/', ''), 'Cygwin has network volumes';
}

subtest 'split' => {
    is-deeply parts(Unix.split('/a//b///c')), ('', '/a//b', 'c'), 'Unix: the dirname has no trailing `/`';
    is-deeply parts(Cyg.split('C:')), ('C:', '.', ''), 'Cygwin: a bare drive';
    is-deeply parts(Win.split('\\\\server\\')), ('', '\\', 'server'), 'Win32: a server is no volume';
}

subtest 'join and catpath' => {
    is Unix.join('', 'x', '/'), 'x/', 'Unix.join adds no second `/`';
    is Unix.catpath('', 'x', '/y'), 'x/y', 'Unix.catpath neither';
    is Cyg.join('', '../d2\\', 'foo'), '../d2/foo', 'Cygwin.join writes `/`';
    is Cyg.join('//s/h', 'a', 'b'), '//s/h/a/b', 'Cygwin.join separates the volume';
    is Win.join('//s/h', 'a', 'b'), '//s/h\\a\\b', 'Win32.join separates the volume';
    is Win.join('C:', 'a', 'b'), 'C:a\\b', '... but not a drive';
    is Win.join('//s/h', '/', '/'), '//s/h', "a network volume's root is implied";
}

subtest 'canonpath and catdir' => {
    is QNX.canonpath('//'), '/', 'QNX: `//` has no node name';
    is QNX.canonpath('//node/a/./b/'), '//node/a/b', 'QNX keeps a node name';
    is QNX.catdir('//a', 'x'), '//a/x', '... in catdir too';
    is Cyg.canonpath('C:/'), 'C:', 'Cygwin: a drive root';
    is Cyg.canonpath('//a'), '//a/', 'Cygwin: a server alone is a directory';
    is Cyg.catdir('a', '\\x'), 'a/x', 'Cygwin.catdir joins at a `\\`';
    is Win.canonpath('//..'), '\\\\..', 'Win32: a server may be named `..`';
    is Win.catfile('c:/x', 'y'), 'C:\\x\\y', 'Win32.catfile upper-cases the drive';
    is Win.catdir(''), '\\', 'Win32.catdir of an empty part is the root';
}

subtest 'is-absolute' => {
    ok Cyg.is-absolute('\\a'), 'Cygwin: `\\a`';
    ok Cyg.is-absolute('C:\\a'), 'Cygwin: `C:\\a`';
    nok Cyg.is-absolute('C:a'), 'Cygwin: not `C:a`';
}

subtest 'rel2abs' => {
    is QNX.rel2abs('a', '//node/z'), '//node/z/a', 'QNX keeps the node name';
    is Win.rel2abs('C:a\\b', '/foo'), '\\foo\\a\\b', 'Win32: a drive-relative path takes the base';
    is Win.rel2abs('C:..', 'C:/bar'), 'C:\\bar\\..', '... `C:..` too';
    is Win.rel2abs('/a', 'C:/bar'), 'C:\\a', 'Win32: a rooted path takes the volume';
    is Win.rel2abs('..', '//server/share/z'), '\\\\server\\share\\z\\..', 'Win32: `..` stays';
    is Cyg.rel2abs('C:/x', '/foo'), 'C:/x', 'Cygwin: a drive is absolute';
    is Cyg.rel2abs('a', 'C:\\bar'), 'C:/bar/a', 'Cygwin: so is the base';
}

subtest 'abs2rel' => {
    is Unix.abs2rel('/', '/'), '/', 'the root from itself';
    is Unix.abs2rel('/..', '/a/b'), '../..', 'no `..` above the root';
    is Unix.abs2rel('.', 'foo'), '..', 'two relative paths';
    is Unix.abs2rel('a', '/'), $*CWD.Str.substr(1) ~ '/a', 'a relative path starts at the current directory';
    is Win.abs2rel('C:/a/b', 'C:/a/c'), '..\\b', 'Win32: one volume';
    is Win.abs2rel('D:/a', 'C:/a'), 'D:\\a', 'Win32: two volumes';
    is Cyg.abs2rel('C:/x', '/foo'), 'C:/x', 'Cygwin: two volumes';
}

done-testing;
