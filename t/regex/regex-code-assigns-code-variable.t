use Test;

# Code in a regex assigns a `&` variable of the enclosing scope (#24508).

plan 7;

{
    my &x;
    "ab" ~~ / a {&x = {9}} /;
    is x(), 9, 'in a code block';
}
{
    my &x;
    "ab" ~~ / a <?{ &x = {8}; True }> /;
    is x(), 8, 'in an assertion';
}
{
    my &x = { 1 };
    "ab" ~~ / a {&x = {7}} /;
    is x(), 7, 'over an earlier value';
}
{
    my &x = { 1 };
    "ab" ~~ / c {&x = {7}} /;
    is x(), 1, 'not when the code is not reached';
}
sub in-a-routine($n) {
    my &x;
    "ab" ~~ / a {&x = { $n }} /;
    x()
}
is in-a-routine(3), 3, 'in a routine';
is in-a-routine(4), 4, 'for each call of the routine';
{
    my &x;
    EVAL q[&x = {5}];
    is x(), 5, 'in an EVAL';
}
