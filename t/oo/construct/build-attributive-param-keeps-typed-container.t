# An attributive `@`/`%` parameter of BUILD assigns into the attribute's typed
# container, so the attribute keeps its declared element type and passes to a
# typed parameter (Build::Graph's `has Str:D @.trans` / `BUILD(:@!trans)`,
# #21844).
use Test;

plan 6;

sub count(Str:D @v) { @v.elems }
sub total(Int %h) { %h.values.sum }

class S {
    has Str:D @.t is required;
    submethod BUILD(:@!t) { }
    method direct { @!t.WHAT.^name }
    method pass { count(@!t) }
}
my $s = S.new(t => <a b>);
is $s.direct, 'Array[Str:D]', 'the attribute read directly keeps its element type';
is $s.pass, 2, 'the attribute binds to a typed array parameter';
is $s.t.WHAT.^name, 'Array[Str:D]', 'the accessor reports the typed array';

class H {
    has Int %.h;
    submethod BUILD(:%!h) { }
    method pass { total(%!h) }
}
my $h = H.new(h => { a => 1, b => 2 });
is $h.pass, 3, 'a typed hash attribute binds to a typed hash parameter';
is $h.h.WHAT.^name, 'Hash[Int]', 'and keeps its value type';

class U {
    has @.u;
    submethod BUILD(:@!u) { }
}
is U.new(u => <x y>).u.WHAT.^name, 'Array', 'an untyped attribute stays a plain Array';
