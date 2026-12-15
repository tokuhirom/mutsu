use Test;

# A `constant` whose initializer is a bare `/.../` regex is computed at parse
# time; the RakuAST frontend must still carry the regex the run left
# (`my constant RX = / ... /` stopped App::Moneymoor and Red from loading).

plan 5;

constant RX = /abc/;
ok "xabcx" ~~ RX, 'constant RX = /.../ matches';

my constant MYRX = / ^ <[a..z]>+ $ /;
ok "abc" ~~ MYRX, 'my constant with anchors matches';
nok "A!" ~~ MYRX, 'my constant with anchors rejects';

our constant OURRX = /b/;
ok "abc" ~~ OURRX, 'our constant regex matches';

sub uses-it($s) { so $s ~~ MYRX }
ok uses-it("xyz"), 'a routine reads the constant regex';
