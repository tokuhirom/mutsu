use Test;

# ADR-21132 D1: `Lock.protect` is a frame row. The VM's call-method ops run a
# block literal of the calling frame inline (the frame path); every other entry
# calls the block as the closure it is (the fallback). The two must agree.

plan 16;

for Lock, Lock::Async -> \L {
    my $l = L.new;
    my $x = 0;
    my $name = 'protect';

    is $l.protect({ $x++; 'direct' }), 'direct', "{L.^name}: direct call answers the block's value";
    is $x, 1, "{L.^name}: direct call writes the frame's local";

    is $l.^find_method('protect')($l, { $x += 10; 'found' }), 'found',
        "{L.^name}: .^find_method answers the block's value";
    is $x, 11, "{L.^name}: .^find_method writes the frame's local";

    is $l."$name"({ $x += 100; 'quoted' }), 'quoted',
        "{L.^name}: a quoted method name answers the block's value";
    is $x, 111, "{L.^name}: a quoted method name writes the frame's local";

    my &block = { $x += 1000; 'passed' };
    is $l.protect(&block), 'passed', "{L.^name}: a block created elsewhere is called as a closure";
    is $x, 1111, "{L.^name}: and writes its own captured local";
}
