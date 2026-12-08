use Test;
use lib 't/lib';
use GatherDefiner;

plan 8;

# A `gather` returned from a module is forced by a caller that never imported
# the module's constants; its body still resolves them where it was written.
is gd-closure()(), 5, 'a closure reads the constant its module imported';
is gd-plain()[0], 5, 'a gather forced by the caller reads it too';
is gd-eager()[0], 5, 'a gather assigned to an array in the module';
is gd-lazy()[0], 5, 'a lazy gather';
is gd-lexical()[0], 5, 'a gather over a lexical copy';
is-deeply gd-loop()[^3].List, (1, 2, 3), 'a lazy gather looping over an imported range constant';

# A gather the module's own code pulls (a recursive one) runs in the module's
# unit already; its body still reads the module's imports at every depth.
is-deeply gd-nested(3).List, (11,), 'a recursive gather pulled by the module itself';
is-deeply (gd-nested(2).List, gd-nested(1).List).flat.List, (8, 6), 'pulled again from the caller';
