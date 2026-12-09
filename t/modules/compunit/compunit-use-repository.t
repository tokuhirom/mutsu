use v6;
use lib 't/lib';
use Test;

# `CompUnit::RepositoryRegistry.use-repository($repo)` puts `$repo` at the
# head of `$*REPO`'s chain and answers it. Called from a module's `sub EXPORT`
# (FindBin::libs), the change outlives the load that ran it.

plan 5;

my $dir = 't/lib-use-repository'.IO.absolute;

{
    my $repo = CompUnit::Repository::FileSystem.new(:prefix($dir));
    my $answer = CompUnit::RepositoryRegistry.use-repository($repo);
    isa-ok $answer, CompUnit::Repository::FileSystem, 'it answers the repository';
    is ~$*REPO.prefix, $dir, 'the repository heads $*REPO';
}

{
    require UseRepoProbe <&probe>;
    is probe(), 'probe-from-extra-repo', 'a module in it can then be loaded';
}

use UseRepoHook;
{
    require UseRepoHookProbe <&hook-probe>;
    is hook-probe(), 'probe-from-hook-repo',
        'a use-repository in a module\'s EXPORT outlives the load';
}

throws-like { CompUnit::RepositoryRegistry.use-repository(42) }, Exception,
    'a value that is no repository is refused';
