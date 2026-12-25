use Test;

# Small differences of the built-in types (#23962).

plan 5;

subtest 'the implicit invocant of an our or my method takes the class only' => {
    plan 6;
    my class A {
        has $.v = 1;
        our method m($x) { $!v + $x }
        my method p() { 'p' }
        method calls-p() { p(self) }
        method calls-p-wrong() { p(5) }
    }
    my class B is A { }
    my &m = A::<&m>;
    is m(A.new, 3), 4, 'an object of the class';
    is m(B.new(v => 2), 3), 5, 'an object of a subclass';
    throws-like { m(5, 3) }, X::TypeCheck::Binding, message => /'expected A'/, 'our method';
    throws-like { A.calls-p-wrong }, X::TypeCheck::Binding, 'my method';
    is A.calls-p, 'p', 'a type object';
    is &m.signature.gist, '(A $:: $x, *%_)', 'the signature names the class';
}

subtest 'a string that is no number in .fmt' => {
    plan 9;
    my $typed = X::Str::Sprintf::Directives::BadType;
    throws-like { 'x'.fmt('%d') }, X::AdHoc, message => /^'Directive d '/, 'a string';
    throws-like { ('x', 2).fmt('%d') }, X::AdHoc, message => /^'Directive d '/, 'a list';
    throws-like { (1+2i).fmt('%d') }, X::AdHoc, message => /^'Directive d '/, 'a Complex';
    throws-like { (a => 'x').fmt('%s %d') }, $typed, 'a Pair';
    throws-like { %(a => 'x').fmt('%s %d') }, $typed, 'a Hash';
    throws-like { %(a => 'x').fmt('%d') }, X::AdHoc, 'the keys of a Hash';
    is '12'.fmt('%03d'), '012', 'a string that is a number';
    is (a => '12').fmt('%s %03d'), 'a 012', 'a Pair with one';
    is 'x'.fmt('%3s'), '  x', 'a string directive';
}

subtest 'rand of a range of Instants or Durations' => {
    plan 3;
    my $now = now;
    my $r = ($now .. $now + 1).rand;
    isa-ok $r, Instant;
    ok $now <= $r <= $now + 1, 'in the range';
    isa-ok (Duration.new(1) .. Duration.new(3)).rand, Duration;
}

subtest 'a Blob is no left operand of x' => {
    plan 2;
    throws-like { my $s = Blob.new(1, 2) x 2 }, X::Buf::AsStr, 'Blob';
    throws-like { my $s = Buf.new(1, 2) x 0 }, X::Buf::AsStr, 'Buf';
}

subtest 'assignment to what a built-in method answers' => {
    plan 5;
    my $b = Buf.new(1, 2);
    throws-like { $b.elems = 3 }, X::Assignment::RO, message => /'Int (2)'/, 'Buf.elems';
    throws-like { $b.bytes = 3 }, X::Assignment::RO, 'Buf.bytes';
    throws-like { now.Rat = 3 }, X::Assignment::RO, 'Instant.Rat';
    throws-like { Date.new('2026-12-25').year = 3 }, X::Assignment::RO,
        message => /'Int (2026)'/, 'Date.year';
    throws-like { $b.no-such-method = 3 }, X::Method::NotFound, 'no such method';
}
