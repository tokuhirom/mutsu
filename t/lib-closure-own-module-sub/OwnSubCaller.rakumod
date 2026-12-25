unit module OwnSubCaller;
use OwnSubMaker;
sub quote($s) { "caller<$s>" }
multi sub kind(Int $) { 'caller int' }
multi sub kind(Str $) { 'caller str' }
my &shared = make-quoter();
our sub by-code-var($s) is export { my &k = make-quoter(); k($s) }
our sub by-value($s) is export { my $k = make-quoter(); $k($s) }
our sub by-shared($s) is export { shared($s) }
our sub by-param($s, &m) is export { m($s) }
our sub by-block($s) is export { make-block()($s) }
our sub by-sub($s) is export { make-sub()($s) }
our sub by-kind($s) is export { my &k = make-kind(); k($s) }
our sub with-my($s) is export { my &k = make-with-my(); k($s) }
our sub nested($s) is export { my &k = make-nested(); k($s) }
our sub by-map(@s) is export { @s.map(make-quoter()).join(',') }
our sub then-own($s) is export { my &k = make-quoter(); k($s) ~ quote($s) }
our sub dies-then-own($s) is export {
    my &k = -> $x { die $x };
    my &q = make-quoter();
    try k($s);
    q($s) ~ quote($s)
}
