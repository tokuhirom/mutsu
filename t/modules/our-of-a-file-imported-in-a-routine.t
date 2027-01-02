use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');

plan 8;

# The routines of a file without a package read its `our` variables also where
# only a routine of the program imports the file.

sub with-import {
    use NoPackageOurs;
    (scaled(2), listed('-'), held('k'), step-by(3), scaled(1))
}

is with-import(), (14, '1-2', 1, 10, 10), 'the first call';
is with-import(), (20, '1-2', 1, 13, 13), 'the second call';

{
    use NoPackageOurs;
    is scaled(2), 26, 'imported in a block';
    is held('k'), 1, 'a hash there';
    is step-by(1), 14, 'a step there';
    is scaled(1), 14, 'the value after it';
}

sub that-writes($value) {
    use NoPackageOurs;
    $n = $value;
    join '|', scaled(1), scaled(2), shown-with('x'), alone(1)
}

is that-writes(7), '7|14|7 x|7', 'a routine that assigns the imported variable';
is that-writes(8), '8|16|8 x|8', 'and again';
