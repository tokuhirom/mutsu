use Test;

# `True` is the default matcher of a CompUnit::DependencySpecification (it
# matches anything): given explicitly it stays `True`, not `Version.new('True')`,
# as a repository's `candidates` passing `$ver // True` relies on.
# Checked against rakudo.

plan 4;

my $spec = CompUnit::DependencySpecification.new(
    short-name      => 'X',
    auth-matcher    => True,
    version-matcher => True,
    api-matcher     => True,
);
is-deeply $spec.version-matcher, True, 'version-matcher True stays True';
is-deeply $spec.api-matcher, True, 'api-matcher True stays True';
is-deeply $spec.auth-matcher, True, 'auth-matcher True stays True';
ok Version.new('1.2') ~~ $spec.version-matcher, 'and matches any version';
