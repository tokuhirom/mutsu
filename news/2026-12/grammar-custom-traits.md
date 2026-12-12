# Custom traits on grammar declarations

Grammar headers now pass custom `is` traits to the same declaration machinery as
class headers, including when evaluated from RakuAST. A trait can add a grammar
method with `.^add_method`, which can then
serve as a subrule and return a match from another grammar.
A capture of that subrule retains the returned match, including its original
subject, nested captures, and actions result.
