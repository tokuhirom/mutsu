# Fixture for t/grammar/slang-methodop-host-token.t: a slang whose `methodop`
# token lets exactly one space stand between a method name and its
# parenthesized arguments. Two spaces stay an error. Only running the token
# itself can tell the two apart.
use v6.e.PREVIEW;

our role OneSpace {
    token methodop(Mu $*DOTTY) {
        <longname> [ ' '? <?before '('> <args> ]?
    }
}

sub EXPORT() {
    $*LANG.refine_slang('MAIN', OneSpace, role { });
    BEGIN Map.new
}
