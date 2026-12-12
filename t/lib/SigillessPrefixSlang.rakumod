# Fixture for t/lang/parsing/slang-sigilless-variable-keywords.t: a slang whose
# `sigilless-variable` token accepts only names that start with `v_`, and only
# while rakudo's `variable-declarator` has `$*IN-DECL` set (as Slang::Nogil's
# `check-keywords` reads it). A name it refuses (`v_sub`) stays an error.
use v6.e.PREVIEW;

my sub allowed(Mu $/) {
    $*IN-DECL eq 'variable' && $/.orig.substr($/.from, 5) ne 'v_sub'
}

our role PrefixNames {
    token sigilless-variable { <?{ allowed($/) }> 'v_' <.ident> }
}

sub EXPORT() {
    $*LANG.refine_slang('MAIN', PrefixNames, role { });
    BEGIN Map.new
}
