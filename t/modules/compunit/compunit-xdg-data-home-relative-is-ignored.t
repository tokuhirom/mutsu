use v6;
use Test;

# The XDG specification calls a relative $XDG_DATA_HOME invalid, and Rakudo
# 2026.12 ignores one. An absolute one holds the default repository.

plan 3;

sub prefixes(Str $data-home) {
    my $code = '.prefix.Str.say for $*REPO.repo-chain.grep(CompUnit::Repository::Installation)';
    my $proc = run $*EXECUTABLE, '-e', $code, :out,
        :env(|%*ENV, XDG_DATA_HOME => $data-home);
    $proc.out.lines(:close).List
}

my $unset = prefixes('');
is-deeply prefixes('relative/data'), $unset, 'a relative path is as good as none';
nok $unset.grep(!*.IO.is-absolute), 'every prefix is absolute then';

my $absolute = $*TMPDIR.add("xdg-data-home-$*PID").absolute;
ok prefixes($absolute).grep(*.starts-with($absolute)), 'an absolute path is used';
