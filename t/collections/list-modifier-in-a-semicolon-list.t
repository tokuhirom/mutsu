use Test;

# `( ...; ... )` holds the value of each statement, also of one with a modifier.
# Each expected text is what Rakudo prints.

plan 8;

{
    
    is ((0; $_ for 1..3; 9).raku).join(' '), '(0, (1, 2, 3), 9)', 'a loop in the middle';
}

{
    
    is ((0; $_ if 1; 9).raku, (0; 7 if 0; 9).raku, (0; 7 unless 0).raku).join(' '), '(0, Any, 9) (0, 9) (0, 7)', 'a condition';
}

{
    
    is ((0; $_ with 5; 9).raku).join(' '), '(0, 5, 9)', 'with';
}

{
    
    is ((0; Empty for 1..2; 1).raku).join(' '), '(0, (), 1)', 'a loop that gives nothing';
}

{
    
    is ((0; 1, 2 for 1..2; 1).raku, (0; 5, if 1).raku).join(' '), '(0, ((1, 2), (1, 2)), 1) (0, (5,))', 'a list before the modifier';
}

{
    
    is ((0; (1, 2) if 1).raku).join(' '), '(0, (1, 2))', 'a list in parentheses';
}

{
    
    is ((0; { $_ + 1 } for 1..2; 3).raku).join(' '), '(0, (2, 3), 3)', 'a block';
}

{
    
    is (($_ for 1..3; 9).raku).join(' '), '((1, 2, 3), 9)', 'a loop first';
}
