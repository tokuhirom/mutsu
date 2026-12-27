unit module EncodedRoutines;

# Routines whose bodies a precompiled load may leave unread until the call.
my $outer = 1;
my $bound = 'first';

multi sub enc-kind(Int $n) is export { "int:{$n + $outer}" }
multi sub enc-kind(Str $s) is export { "str:$s" }
multi sub enc-kind(*@rest) is export { "rest:{@rest.elems}" }

sub enc-rebind($to) is export { $bound := $to; $bound }
sub enc-bound() is export { $bound }
sub enc-bump() is export { ++$outer }

class EncHolder is export {
    my $made = 0;
    my sub helper($n) { $made += $n; $made }
    our sub shared($n) { helper($n) }
    method add($n) { helper($n) }
    method made() { $made }
}

multi sub enc-nested(Int $n) is export {
    my multi sub inner(0) { 'zero' }
    my multi sub inner(Int $m) { "inner:$m" }
    inner($n)
}
