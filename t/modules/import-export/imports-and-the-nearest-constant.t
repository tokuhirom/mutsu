use lib 't/lib';
use Test;
use BodyImportNearest;
use BodyImportNoFileUse;

# A bare word in a package means the nearest declaration or import around it,
# whatever the program that loads the file calls by the name.
constant KV = 55;

plan 20;

is KV, 55, 'the constant of the program';

is BINFOwn::known(), 3, 'a constant of a package beside one that imports the name';
is BINFOwn::in-block(), '33', '... in a block';
is BINFOwn::Inner.asked, 3, '... in a method of a class inside';
is BINFImports::known(), 8, 'the package with the import';
is BINFImports::Nearer::known(), 9, 'the import of a class inside it';
is BINFImports::Nearer::in-variable(), 9, '... assigned to a variable';
is BINFImports::Nearer.asked, 9, '... in a method';

is BINOwn::known(), 3, 'a constant of a package in a file that imports the name';
is BINOwn::in-block(), '33', '... in a block';
is BINOwn::Inner.asked, 3, '... in a method of a class inside';
is BINImports::known(), 8, 'another import in a package of the file';
is BINImports::Again::known(), 9, "the import of the file, repeated in a class";
is BINImports::Again::in-block(), '99', '... in a block';
is BINImports::Again::in-default(), '99', "... in a parameter's default";
is BINImports::Again.asked, 9, '... in a method';
is BINImports::Keeps.asked, 4, 'a sigilless variable of a class over an import around it';
is BINImports::Takes::known(), 8, 'a class that takes the name from around it';

module Around {
    my \KV := 6;
    our sub known { KV }
}
is Around::known(), 6, 'a sigilless variable of a package of the program';
is KV, 55, 'the constant of the program is the same';
