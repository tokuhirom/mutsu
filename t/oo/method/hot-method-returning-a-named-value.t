use Test;

# A method whose signature names the value it returns (`--> True`, an enum
# value) answers that value however often it has run: the compiled body of a
# hot method handed out the value of its last statement instead (DBIish's
# `reset-err`, #24423).

plan 9;

enum Colour <Red Green>;

class Handle {
    has $.parent;
    has $!last;
    method note-last($e) { $!last = $e; $!parent.?note-last($e) }
    method reset(--> True) { self.note-last(Nil) }
    method same($x) { $x }
    method no(--> False) { self.same(2) }
    method none(--> Empty) { self.same(2) }
    method number(--> 5) { self.same(2) }
    method red(--> Red) { self.same(Green) }
    method other-red(--> Colour::Red) { self.same('x') }
    method any-colour(--> Colour) { self.same(Green) }
    method early($x --> True) { return if $x; self.same(2) }
    method check { with self.reset { 'defined' } else { 'undefined' } }
}

my $h = Handle.new(parent => Handle.new);

sub answers(&call) { (call().raku for ^600).unique.join(' ') }

is answers({ $h.reset }), 'Bool::True', '--> True';
is answers({ $h.no }), 'Bool::False', '--> False';
is answers({ $h.none }), Empty.raku, '--> Empty';
is answers({ $h.number }), '5', '--> 5';
is answers({ $h.red }), Red.raku, 'an enum value';
is answers({ $h.other-red }), Red.raku, 'a qualified enum value';
is answers({ $h.any-colour }), Green.raku, 'an enum type is still a check';
is answers({ $h.early($++ %% 2) }), 'Bool::True', 'a bare return';
is answers({ $h.check }), '"defined"', 'the caller sees the named value';
