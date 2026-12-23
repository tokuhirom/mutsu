use Test;

# A type and a routine of one name imported together: the bare word and
# `Name(...)` are the type, `&Name` is the routine (#23323).
plan 7;

my module Both {
    enum Day is export <Mon Tue>;
    sub Day is export { 'sub Day' }
    class Kind is export { }
    sub Kind($x?) is export { 'sub Kind' }
}
import Both;

nok Day.defined, 'the bare word is the enum';
is Day.^name, 'Day', 'and has its name';
is Day(1), Tue, 'a call coerces to the enum';
is &Day(), 'sub Day', 'the sigil reaches the routine';
nok Kind.defined, 'the bare word is the class';
isa-ok Kind(Kind.new), Kind, 'a call coerces to the class';
is &Kind(3), 'sub Kind', 'the sigil reaches the routine';
