use lib 't/lib';
use Test;
use BarewordLexicalScope;

plan 14;

# A routine reads a `constant` or type of the scope it is written in, never a
# same-named one of the code that calls it, on its first call and later ones.
constant LABEL = 'file';
constant LIST = (1, 2);
my constant PRICE = 1.5;
class Thing { method where-from { 'file' } }

sub only-label(Int:D $a) { LABEL }
sub only-list(Int:D $a) { LIST.join(',') }
sub only-price(Int:D $a) { PRICE }
sub only-type(Int:D $a) { Thing.where-from }
multi sub multi-label(Int:D $a) { LABEL }
multi sub multi-label(Str:D $a) { "str-" ~ LABEL }

is (own-label(1) xx 3).join(' '), 'module module module', 'an imported sub, called from the mainline';
is (own-label-multi(1) xx 3).join(' '), 'module module module', 'an imported multi';
is (own-list(1) xx 3).join(' '), 'm,n m,n m,n', 'an imported sub reading a list constant';
is (own-type(1) xx 3).join(' '), 'module module module', "an imported sub reading its module's own class";

{
    my constant LABEL = 'block';
    my constant LIST = (8, 9);
    my constant PRICE = 9.5;
    my class Thing { method where-from { 'block' } }
    is (only-label(1) xx 3).join(' '), 'file file file', "a sub called from a block with its own constant";
    is (only-list(1) xx 3).join(' '), '1,2 1,2 1,2', 'the same for a list constant';
    is (only-price(1) xx 3).join(' '), '1.5 1.5 1.5', 'the same for a Rat constant';
    is (only-type(1) xx 3).join(' '), 'file file file', 'the same for a class';
    is (multi-label(1), multi-label('x')).join(' '), 'file str-file', 'the same for a multi';
    is (own-label(1) xx 2).join(' '), 'module module', 'the same for an imported sub';
    is LABEL, 'block', "the block still reads its own";
}

sub outer() {
    my constant LABEL = 'routine';
    sub inner(Int:D $a) { LABEL }
    (inner(1), inner(1), only-label(1), own-label(1)).join(' ')
}
is outer(), 'routine routine file module', 'a nested sub reads its enclosing routine, others their file';
is outer(), 'routine routine file module', 'and again';

sub deep(Int:D $n) { my constant LABEL = 'deep'; $n ?? deep($n - 1) !! only-label($n) }
is deep(3), 'file', 'through several frames that declare the name';
