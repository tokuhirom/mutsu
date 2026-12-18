# A multi winner with named parameters or defaults also skips re-resolution

The type-keyed multi winner cache served only winners the positional light bind takes. A winner
with a named parameter, a default or `is copy` (`multi sub d($k, $x, :$m = 1)`) resolved its
candidates and matched its proto's signature again on every call, and the failed attempt to cache
it cost more on each call. Such a winner is now cached too; a later call with the same argument
types enters it through the same by-definition call the generic path makes, skipping only the
resolution. A `proto`/`multi` pair with one named default costs 28.4k instructions per call, down
from 39.5k.
