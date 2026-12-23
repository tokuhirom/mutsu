use Test;
plan 17;

# The callback of `.grep` and `.first` binds its parameters as any call does:
# types and `where` are checked, and a writable parameter is the element.

throws-like { (1, 2).grep(-> Int $a, Str $b { True }).eager }, X::TypeCheck::Binding::Parameter,
    'a type is checked for each parameter of the chunk';
throws-like { (1, 2, 3).grep(-> $a where * < 3 { True }).eager },
    X::TypeCheck::Binding::Parameter, 'a where clause is checked';
throws-like { (1, 2).first(-> Str $a { True }) }, X::TypeCheck::Binding::Parameter,
    '.first checks the type';
throws-like { (1, 2, 3).grep(-> Int $a, Int $b { True }).eager }, Exception,
    message => /'Too few positionals passed; expected 2 arguments but got 1'/,
    'an incomplete last chunk';
throws-like { (1, 2, 3).grep(-> Int $a, Int $b? { True }).eager }, Exception,
    message => /'Too few positionals passed; expected 2 arguments but got 1'/,
    'an incomplete last chunk of a typed block with an optional parameter';

is-deeply (1, 2, 3, 4).grep(-> Int $a, Int $b { $b > 2 }).List, ((3, 4),), 'typed pairs';
is-deeply <1 2 3>.grep(-> Int() $a { $a > 2 }).elems, 1, 'a coercion';
is-deeply (1, 2, 3).grep(-> Int $a { next if $a == 2; True }).List, (1, 3), 'next';
is-deeply (1, 2, 3).grep(-> Int $a { True }, :k).List, (0, 1, 2), ':k';

{
    my @a = 1, 2;
    @a.grep(-> $a is rw { $a++; True }).eager;
    is-deeply @a, [2, 3], 'is rw';
    @a.grep(-> Int $a is rw { $a++; True }).eager;
    is-deeply @a, [3, 4], 'a typed is rw';
    @a.grep(-> Int $a is raw { $a++; True }).eager;
    is-deeply @a, [4, 5], 'is raw';
    @a.grep(-> \a { a++; True }).eager;
    is-deeply @a, [5, 6], 'sigilless';
    @a.first(-> Int $a is rw { $a++; True });
    is-deeply @a, [6, 6], '.first stops at the match';
}
{
    my @a = 1, 2, 3, 4;
    @a.grep(-> $a is rw, $b { $a = $b; True }).eager;
    is-deeply @a, [2, 2, 4, 4], 'one writable parameter of two';
}
{
    my @a = 1, 2;
    my $s = @a.grep(-> $a is rw { $a++; True });
    is $s.head, 2, 'a pulled prefix';
    is-deeply @a, [2, 2], '... writes only the elements it read';
}
