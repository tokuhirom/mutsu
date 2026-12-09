use Test;
use NativeCall;

# ADR-11276 §9.245: the VM's native fast path has no `REPR`/`WHERE` gate of its
# own; a hot call site on a NativeCall handle reaches `Mu`'s rows, which consult
# the handle registry, and never the ordinary instance's answer.

plan 6;

class S is repr('CStruct') { has int32 $.a }

sub repr-of($x) { $x.REPR }
sub where-of($x) { $x.WHERE }

my $s = S.new(a => 1);
my $c = CArray[int32].new(1, 2);
my int32 @n = 1, 2;

my (%s, %c, %n, %w);
for ^300 {
    %s{repr-of($s)}++;
    %c{repr-of($c)}++;
    %n{repr-of(@n)}++;
    %w{where-of($s) == $s.WHERE}++;
}

is-deeply %s.keys.List, ('CStruct',), 'a CStruct instance, every iteration';
is-deeply %c.keys.List, ('CArray',), 'a CArray, every iteration';
is-deeply %n.keys.List, ('VMArray',), 'a native array, every iteration';
is-deeply %w.keys.List, ('True',), 'a CStruct instance keeps one address';
is repr-of(42), 'P6opaque', 'an ordinary value through the same site';
is repr-of(S), 'CStruct', 'a CStruct type object through the same site';
