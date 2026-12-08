use Test;

# `IO::Path.absolute` canonicalizes as `IO::Spec::Unix.rel2abs` does: `.`
# segments and repeated slashes go, `..` stays (#20476).

plan 7;

is '/a/./b'.IO.absolute, '/a/b', 'a "." segment in an absolute path';
is '/a//b/'.IO.absolute, '/a/b', 'repeated and trailing slashes';
is '/a/../b'.IO.absolute, '/a/../b', '".." is kept';
is 'x'.IO.absolute('/base/./d'), '/base/d/x', 'a "." segment in the base';
is '../y'.IO.absolute('/p/q'), '/p/q/../y', 'a relative ".." against a base';
is './x'.IO.absolute, $*CWD.absolute ~ '/x', 'a leading "./"';
is '.x.yml'.IO.parent.absolute, $*CWD.absolute, 'the parent of a relative file';
