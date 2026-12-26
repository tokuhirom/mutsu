use Test;

# A routine that ends with a call hands on the read-only Scalar the callee
# returned for its plain parameter, whichever way the call runs (#24825).

plan 23;

sub kind(\p) { p.VAR.^name }
sub id($a) { $a }

sub with-state($a) { state $z; id($a) }
is kind(with-state(1)), 'Scalar', 'a routine with a state variable';
sub with-return($a) { state $z; return id($a) }
is kind(with-return(1)), 'Scalar', 'the same with `return`';
sub named(:$a) { id($a) }
is kind(named(a => 1)), 'Scalar', 'a named parameter';
sub in-if($a) { if $a { id($a) } else { 0 } }
is kind(in-if(1)), 'Scalar', 'out of an `if`';
sub in-ternary($a) { state $z; $a ?? id($a) !! 0 }
is kind(in-ternary(1)), 'Scalar', 'out of a ternary';
sub in-do($a) { do { id($a) } }
is kind(in-do(1)), 'Scalar', 'out of a `do` block';
sub typed($a --> Int) { state $z; id($a) }
is kind(typed(1)), 'Scalar', 'through a return type';
multi cand(Int $a) { id($a) }
multi cand(Str $a) { state $z; id($a) }
is kind(cand(1)), 'Scalar', 'a multi candidate';
is kind(cand('a')), 'Scalar', 'and another';
my &anon = sub ($a) { return id($a) };
is kind(anon(1)), 'Scalar', 'an anonymous sub';
throws-like { with-state(1) = 2 }, Exception, 'the Scalar is read-only';

class A {
    method id($a) { $a }
    method tail($a) { self.id($a) }
    method ret($a) { return self.id($a) }
}
is kind(A.tail(1)), 'Scalar', 'a method';
is kind(A.ret(1)), 'Scalar', 'a method with `return`';
my %seen;
%seen{kind(A.tail(1)) ~ kind(with-return(1)) ~ kind(id(1))}++ for ^500;
is-deeply %seen, %('ScalarScalarScalar' => 500), 'and stays so in a hot loop';

my $n = 0;
$n++ for with-state((1, 2, 3));
is $n, 1, 'a list in such a Scalar is one item';

# The container of a variable is still not handed on.
my $var = 5;
sub rw-var() is rw { $var }
sub plain($a) { rw-var() }
is kind(plain(1)), 'Int', 'a writable container is read';
throws-like { plain(1) = 3 }, Exception, 'and cannot be assigned through';

# Read where a value is asked for.
class W {
    multi method m(Int $x where id($x > 1)) { 'big' }
    multi method m(Int $x) { 'small' }
}
is W.m(2), 'big', 'the verdict of a `where` clause';
is W.m(1), 'small', 'a false verdict';
throws-like { die with-state(X::AdHoc.new(payload => 'boo')) }, X::AdHoc,
    message => 'boo', 'an exception to `die` with';
sub failing { fail id(X::AdHoc.new(payload => 'bad')) }
my $failure = failing();
is $failure.exception.message, 'bad', 'an exception to `fail` with';
$failure.so;
throws-like { die id('text') }, X::AdHoc, message => 'text', 'a message';
my $warned;
{ warn id('careful'); CONTROL { when CX::Warn { $warned = .message; .resume } } }
is $warned, 'careful', 'a warning';
