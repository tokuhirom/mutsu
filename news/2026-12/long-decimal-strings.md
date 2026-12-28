# Long decimal strings turn into numbers faster

- A decimal string of more than 38 digits (`"0.17267316464601142810085377187657".Numeric`,
  or such a number in a JSON file) is reduced by the powers of 2 and 5 it holds
  instead of by a general greatest common divisor.
- Type checks on a `Rat` or `FatRat` too big for machine integers are
  remembered as they already were for small ones.
