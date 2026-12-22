use Test;
use lib 't/lib';
use FileImport::CI;

# A type a module file declares sees the bare type names the file itself
# imported, wherever its code runs (#23078). The file has no `unit`
# declaration, so its imports are GLOBAL's, and one of its types has the
# module's own name.

plan 8;

is NativeCI.new.hi, 'hi from the import', 'an attribute default names the imported type';
is NativeCI.new.kind.^name, 'FileImport::Git', 'the default is the type, not its name';
is NativeCI.new.type.^name, 'FileImport::Git', 'so does a method';
is NativeCI.new.typed, 'hi from the import', 'and a typed variable';
ok NativeCI.new.matches(FileImport::Git.new), 'and a smartmatch';
is NativeCI.new.param(FileImport::Git.new), 'hi from the import', 'and a parameter type';
is NestedCI.new.hi, 'hi from the nested class', "a class's own nested type outranks the import";
is FileImport::NativeCI.new.hi, 'hi from the import', 'the same through the full name';
