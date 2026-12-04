use Test;

# A multi called through a code value hands an element over as its
# container when the candidate binds it raw (`\v`) or `is rw`, as a direct
# call of the multi does.

plan 5;

my @a = 1, 2, 3;

proto sub q(|) {*}
multi sub q(\v) { v = 9 }
multi sub q(\v, \w) { w = 8 }
my &h = &q;
h(@a[0]);
is @a[0], 9, 'a captured multi writes its raw parameter';
&q(@a[1], @a[2]);
is @a[2], 8, '&q(...) writes the second raw parameter';

my &lex = { my proto sub r(|) {*}; my multi sub r(\v) { v = 7 }; &r }();
lex(@a[0]);
is @a[0], 7, 'a lexical proto returned from a block writes its raw parameter';

multi sub s($v is rw) { $v = 6 }
multi sub s(Str $v) { }
my &sv = &s;
sv(@a[1]);
is @a[1], 6, 'an `is rw` candidate reached through a code value writes';

multi sub t(Int $v) { $v + 1 }
multi sub t(Str $v) { }
my &tv = &t;
is tv(@a[0]), 8, 'a read-only candidate still reads the value';
