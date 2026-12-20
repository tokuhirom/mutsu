use Test;
plan 4;

# A Proxy argument (an `is rw` AT-KEY result) is read through when it binds a
# typed positional of a routine that also takes a named parameter (#22876,
# XML::Entity's decode-xml-entities in CSS::Selector::To::XPath).
class C {
    method AT-KEY($k) is rw {
        Proxy.new(FETCH => method () { "v-$k" }, STORE => method ($v) { })
    }
}
sub f(Str $in, Bool :$numeric) { "got $in" }
my $c = C.new;
is f($c<a>), 'got v-a', 'first call';
is f($c<b>), 'got v-b', 'a later call';
my @l = C.new, C.new;
is @l.map({ f(.<x>) }).join(','), 'got v-x,got v-x', 'from a topic in a loop';
sub g(Str $in, Bool :$numeric) { f($in) ~ '!' }
is g($c<c>), 'got v-c!', 'through another call';
