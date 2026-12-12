use Test;

# A hyper method call over a Buf/Blob rebuilds the receiver's type when every
# result is storable, and answers a List when it is not (#21517).

plan 11;

is-deeply Buf.new(1, 2)».succ, Buf.new(2, 3), '».succ keeps Buf';
is blob8.new(1, 2)».succ.^name, 'Blob[uint8]', 'blob8 stays Blob[uint8]';
is buf16.new(1, 2)».succ.^name, 'Buf[uint16]', 'buf16 stays Buf[uint16]';
is-deeply Buf.new(255)».succ, Buf.new(0), 'an out-of-range result wraps';
is-deeply Buf.new()».succ, Buf.new(), 'empty buffer';
is-deeply Buf.new(1, 2)».Str, ("1", "2"), 'non-Int results give a List';
is-deeply Buf.new(1, 2)».Num, (1e0, 2e0), 'Num results give a List';
is Buf.new(1, 2)».elems.^name, 'List', 'a nodal method gives a List';
is-deeply Buf.new(1, 2)».&{ -$_ }, Buf.new(255, 254), '».& block keeps Buf';
is-deeply Buf.new(1, 2)».&{ True }, Buf.new(1, 1), 'a Bool result stores as Int';
is-deeply Buf.new(1, 2)».&{ $_ ~ "a" }, ("1a", "2a"), '».& with Str results gives a List';
