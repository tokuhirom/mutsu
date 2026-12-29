use Test;

# `$Dir` and a type `Dir` are two entries of a stash (#25252).
plan 9;

my $Dir = 5;
class Dir { }
is ::<$Dir>, 5, '`::<$Dir>` is the variable';
is ::<Dir>.^name, 'Dir', '`::<Dir>` is the type';
is MY::<$Dir>, 5, '`MY::<$Dir>`';
is LEXICAL::<$Dir>, 5, '`LEXICAL::<$Dir>`';

my $Alone = 3;
nok ::<Alone>:exists, 'a variable alone is no entry `Alone`';
nok MY::<Alone>:exists, 'nor in `MY::`';
ok MY::<$Alone>:exists, 'but `$Alone` is';
is MY::.keys.grep(/Alone/).List, ('$Alone',), 'and the only one listed';
{
    is OUTER::<$Alone>, 3, 'through `OUTER::`';
}
