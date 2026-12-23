# Fixture for t/lang/parsing/slang-identifier-lengthens-every-name.t: the shape
# of Slang::Subscripts, an `identifier` token that takes subscript digits.
use v6.e.PREVIEW;

my role SubscriptDigits {
    token identifier {
        <.ident>
        [
          [ <.apostrophe> | <[₀₁₂₃₄₅₆₇₈₉]>+ ]
          <.ident>
        ]* <[₀₁₂₃₄₅₆₇₈₉]>*
    }
}

use Slangify SubscriptDigits, Mu;
