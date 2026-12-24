use Test;
use lib $?FILE.IO.parent(2).add("lib").Str;

# A `use` in a block or routine imports for that scope alone, also when what it
# imports is a lexical (`my`) type of the module (#23551).

plan 16;

my &from-block;
{
    use LexicalTypeExports;
    is Zork.who, "zork", "a lexical class is imported into the block";
    is Range.who, "range", "one named like a core type hides that type there";
    nok (1 .. 2) ~~ Range, "... and a core range is none of it";
    is (class { also does Hums }).new.hum, "hum", "a lexical role is imported";
    &from-block = { Zork.new.who ~ Range.new.who };
}
ok (1 .. 2) ~~ Range, "the core type has its name back after the block";
is Range.new(1, 3).elems, 3, "... and is what the name builds";
nok Range.^can("who"), "... not the module's class";
throws-like 'Zork.who', X::Undeclared::Symbols, "the lexical class is undeclared after the block";
throws-like 'my Zork $z', X::Comp, "... as a variable's type too";
nok ::("Zork").defined, "... and in a symbolic lookup";
is from-block(), "zorkrange", "a closure of the block keeps the block's types";

sub imports-inside { use LexicalTypeExports; Zork.new.who }
is imports-inside() xx 2, "zork zork", "a routine imports for itself, on every call";
throws-like 'Zork.who', X::Undeclared::Symbols, "... and leaves nothing behind";

{
    use LexicalTypeExports;
    is zork-of-module(), "zork/range", "the module's own routine sees its types";
    is Zork.who, "zork", "a second block imports the class again";
}

{
    use LexicalTypeExports :extra;
    is Tagged.who, "tagged", "a tagged lexical class comes with its tag";
}
