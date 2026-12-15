use Test;
use lib $?FILE.IO.parent(3).add('lib');
use ExportSubSameNameClass;

plan 2;

# The exported `sub conv` is imported, not the class body's `sub conv` of the
# class that shares the module's name (IConv).
is conv("s", :to<x>), 'outer s x, inner 1 2', 'the exported sub is the one imported';
is &conv.signature.params[0].type.^name, 'Str', 'the imported routine is the unit sub';
