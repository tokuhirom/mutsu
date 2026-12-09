use Test;
use NativeCall;

# ADR-11276 §9.244: `.REPR` and `.WHERE` of a NativeCall handle are `Mu`'s
# rows, which consult the handle registry, by every call route.

plan 12;

class S is repr('CStruct') { has int32 $.a }
my $s = S.new(a => 1);
my $c = CArray[int32].new(1, 2, 3);
my int32 @n = 1, 2;

my $repr = 'REPR';
my $where = 'WHERE';

is $s.REPR, 'CStruct', 'a CStruct instance';
is $s."$repr"(), 'CStruct', '... through a dynamic name';
is $c.REPR, 'CArray', 'a CArray';
is $c."$repr"(), 'CArray', '... through a dynamic name';
is @n.REPR, 'VMArray', 'a native array';
is @n."$repr"(), 'VMArray', '... through a dynamic name';
is S.REPR, 'CStruct', 'a CStruct type object';
is 42.REPR, 'P6opaque', 'an ordinary value';

ok $s.WHERE > 0, 'a CStruct instance has an address';
is $s."$where"(), $s.WHERE, '... the same through a dynamic name';
ok $c.WHERE > 0, 'a CArray has an address';
is $c."$where"(), $c.WHERE, '... the same through a dynamic name';
