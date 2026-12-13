use Test;
use NativeCall;

# A CStruct attribute typed as a `is repr('CPointer')` class reads back as
# that class, its type object when the field is NULL.

plan 5;

class Handle is repr('CPointer') { method kind { 'handle' } }
class Node is repr('CStruct') {
    has Handle $.h;
    has Pointer $.raw;
}

my $empty = Node.new;
ok $empty.h === Handle, 'a NULL CPointer field is the type object of its class';
ok $empty.raw === Pointer, 'a NULL Pointer field is still Pointer';

sub malloc(size_t --> Handle) is native { * }
sub free(Handle) is native { * }

my $handle = malloc(16);
my $node = Node.new;
# Write the address into the struct's memory, as C would.
nativecast(CArray[size_t], $node)[0] = +nativecast(Pointer, $handle);
isa-ok $node.h, Handle, 'a field C filled in reads back as its class';

my $view = nativecast(Node, nativecast(Pointer, $node));
isa-ok $view.h, Handle, 'a field read from C memory is the declared CPointer class';
is $view.h.kind, 'handle', 'and answers that class\'s methods';

free($handle);
