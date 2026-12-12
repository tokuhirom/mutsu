# Fixture for t/grammar/slang-pointy-block-starter-host-token.t: a slang whose
# `pointy-block-starter` token is a real regex, not a list of literals, so
# only running the token itself can tell where a pointy block starts.
use v6.e.PREVIEW;

our role Starter {
    token pointy-block-starter { '->' | '<->' | <[λΛ]> <?before \s> }
}

sub EXPORT() {
    $*LANG.refine_slang('MAIN', Starter, role { });
    BEGIN Map.new
}
