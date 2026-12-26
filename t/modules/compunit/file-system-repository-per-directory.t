use v6;
use Test;

# #24491: there is one CompUnit::Repository::FileSystem for a directory, and a
# relative prefix goes by `$*CWD`.

plan 8;

my $dir = $*TMPDIR.add("mutsu-fs-repo-{$*PID}-{now.Num}");
.mkdir for $dir, $dir.add('one'), $dir.add('two');
LEAVE { try .rmdir for $dir.add('one'), $dir.add('two'), $dir }

sub repo($name) { CompUnit::Repository::FileSystem.new(:prefix($dir.add($name).Str)) }

ok repo('one') === repo('one'), 'the same directory, asked for in two calls';
nok repo('one') === repo('two'), 'two directories';
is repo('one').WHICH, repo('one').WHICH, '.WHICH';

for <one two> -> $name {
    indir $dir.add($name), {
        my $repo = CompUnit::Repository::FileSystem.new(:prefix<.>);
        is $repo.prefix.absolute.IO.resolve, $dir.add($name).resolve, "the prefix . inside $name";
        ok $repo === CompUnit::Repository::FileSystem.new(:prefix<.>), 'and it is one repository';
    }
}
is repo('two').prefix.basename, 'two', 'the prefix is kept';
