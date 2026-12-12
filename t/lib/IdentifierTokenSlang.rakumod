# Fixture for t/grammar/slang-identifier-host-token.t: a slang whose
# `identifier` token lets a name end in an interrobang, but only right before
# a non-word character, so only running the token itself can tell where a
# name ends. It overrides `identifier` alone; rakudo's `name` calls it.
use v6.e.PREVIEW;

our role Interrobang {
    token identifier { <.ident> [ <.apostrophe> <.ident> ]* [ '‽' <?before \W> ]? }
}

sub EXPORT() {
    $*LANG.refine_slang('MAIN', Interrobang, role { });
    BEGIN Map.new
}
