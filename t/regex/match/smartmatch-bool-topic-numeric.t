use Test;

# A Bool is an Int (0/1), and Numeric.ACCEPTS compares numerically, so a Bool
# topic smartmatches a numeric matcher (#21468, JS::Minify).

plan 11;

ok  True ~~ 1,      'True ~~ 1';
ok  False ~~ 0,     'False ~~ 0';
nok True ~~ 2,      'True !~~ 2';
nok False ~~ 1,     'False !~~ 1';
ok  True ~~ 1.0,    'True ~~ 1.0';
ok  False ~~ 0e0,   'False ~~ 0e0';
ok  1.ACCEPTS(True), '1.ACCEPTS(True)';
ok  True ~~ Int,    'a Bool is still an Int';
nok True ~~ False,  'a Bool matcher still decides the match';

my $hit = do given True { when 1 { 'one' }; default { 'other' } };
is $hit, 'one', 'given True { when 1 }';

sub strip(Bool :$debug = False) {
    given $debug { when 1 { 'stripped' }; default { 'kept' } }
}
is strip(:debug), 'stripped', 'the JS::Minify strip_debug switch';
