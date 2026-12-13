# `import Note` of a class declared inside `unit package P` imports the
# routines `P::Note` exports, and those routines see `Note` as `P::Note`
# (Music::Helpers, #21786).
unit package P;
use Test;

plan 6;

class Note is export {
    has $.v;
    multi infix:<+>(Note:D $a, Int $i --> Note) is export { Note.new(v => $a.v + $i) }
    sub note-name() is export { Note.^name }
}
import Note;

is (Note.new(v => 1) + 2).v, 3, 'an imported operator builds the class it was declared in';
is note-name(), 'P::Note', 'an imported sub sees the class by its qualified name';
is Note.^name, 'P::Note', 'the class keeps its qualified name after the import';

package Inner {
    class Leaf {
        sub leaf() is export { Leaf.^name }
    }
    import Leaf;
    is leaf(), 'P::Inner::Leaf', '`import` of a class in a package block finds its exports';
}

class Q {
    sub make-q() is export { Q.new }
}
import Q;
isa-ok make-q(), Q, 'an imported sub constructs its own class';
is make-q().^name, 'P::Q', 'the constructed object is of the qualified class';
