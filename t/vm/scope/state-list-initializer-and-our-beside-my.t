use Test;

plan 4;

# state (@foo) = ...
{
    my $calls = 0;
    sub g { $calls++; 1, 2, 3 }
    sub counted { state (@foo) = g; @foo.push: 9; @foo.elems }
    counted; counted;
    is counted(), 6, '`state (@foo) = g` keeps its array';
    is $calls, 1, 'and evaluates the initializer once';
}

# `our` redeclared
{
    our $d = 5;
    { my $d = 7; { my $e = $d; }; is $d, 7, 'a `my` variable beside an `our` of the same name keeps its value' }
    is $d, 5, 'and so does the `our` one';
}
