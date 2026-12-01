use Test;
use nqp;

plan 3;

# The parameter and literal result keep these routines eligible for TRIR.
# A typed array declaration must carry its native element type in that path.
sub push-str($v) { my str @out; nqp::push_s(@out, "a"); 1 }
sub push-int($v) { my int @out; nqp::push_i(@out, 12); 2 }
sub push-num($v) { my num @out; nqp::push_n(@out, 1e0); 3 }

is push-str(0), 1, 'push_s accepts a str array in TRIR';
is push-int(0), 2, 'push_i accepts an int array in TRIR';
is push-num(0), 3, 'push_n accepts a num array in TRIR';
