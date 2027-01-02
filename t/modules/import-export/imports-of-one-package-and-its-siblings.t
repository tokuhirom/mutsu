use lib 't/lib';
use Test;
use BodyImportSiblings;
use BodyImportBesideFile;

# What a `use` in the body of a package imports is known in that package. The
# other packages of the file, and the file, keep their own names.

plan 11;

is BodyImportSiblings::Takes::known(), 8, 'the package with the use';
is BodyImportSiblings::Takes::Inner::known(), 8, 'a package inside it';
is BodyImportSiblings::Takes::Own::known(), 5, 'a class inside it with its own';
is BodyImportSiblings::Folded::known(), 3, 'a constant of another package';
is BodyImportSiblings::Folded::in-block(), 3, '... in a block';
is BodyImportSiblings::Typed::known(), 'Int', '... that holds a type';
is-deeply BodyImportSiblings::Listed::known(), [3], '... that holds an array';
is BodyImportSiblings::Classy::known(), 4, 'a constant of a class';
is BodyImportSiblings::Classy.new.asked, 4, '... in a method';
is BodyImportBesideFile::Takes::known(), 8, 'the import beside a constant of the file';
is BodyImportBesideFile::Reads::known(), 3, 'a constant of the file';
