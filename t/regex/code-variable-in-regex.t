use Test;

# A `&` with a name right behind it is a code variable, whose value a regex
# interpolates as that of `$(&b)`. With a blank behind it, it is the
# conjunction operator.

plan 41;

my &b   = /x/;
my &b-c = /y/;

is ("axc" ~~ /a &b c/).Str,        'axc',  'a regex in a code variable is matched';
is ("ax" ~~ /a&b/).Str,            'ax',   'no blank is needed in front';
is ("ax" ~~ /a &&b/).Str,          'ax',   'a doubled & reads the same variable';
is ("ay" ~~ /a &b-c/).Str,         'ay',   'a kebab-case name is read in full';
is ("ay" ~~ /a &&b-c/).Str,        'ay',   '... also behind a doubled &';
is ("axxxc" ~~ /a &b+ c/).Str,     'axxxc', 'a quantifier applies';
is ("ax,ax" ~~ /[a &b]+ % ","/).Str, 'ax,ax', 'in a separated group';
is ("AX" ~~ /:i a &b/),            Nil,    ':i does not reach the inserted regex';
nok "ab" ~~ /a &b/,                        'the name itself is not matched';

# conjunctions
is ("ab" ~~ /a . & .b/).Str,       'ab',   '& with blanks is a conjunction';
is ("ab" ~~ /a . && .b/).Str,      'ab',   'so is &&';
is ("x" ~~ /. & &b/).Str,          'x',    'a variable as a conjunct';
nok "z" ~~ /. & &b/,                       '... which has to match';
is ("ab" ~~ /a &&&b/),             Nil,    'three & are the operator and a dropped one';

# a & that opens a branch is dropped
is ("b" ~~ /&b/).Str,              'b',    'at the start';
is ("b" ~~ /&&b/).Str,             'b',    'doubled at the start';
is ("ab" ~~ /a [&b]/).Str,         'ab',   'at the start of a group';
is ("b" ~~ /a |&b/).Str,           'b',    'behind |';
is ("b" ~~ /a || &b/).Str,         'b',    'behind ||';

# quoted and escaped
is ("a&b" ~~ /a '&b'/).Str,        'a&b',  'quoted';
is ("a&b" ~~ /a \&b/).Str,         'a&b',  'escaped';
is ("a&" ~~ /a <[&b]>/).Str,       'a&',   'in a character class';
is ("ax" ~~ /a { 1 && &b } x/).Str, 'ax',  'in a code block';

# where the regex stands
grammar G { token TOP { a &b } }
is G.parse("ax").Str,              'ax',   'in a token of a grammar';
sub f { "ax" ~~ /a &b/ }
is f().Str,                        'ax',   'in a sub';
is (do for /x/, /y/ -> &c { ("ay" ~~ /a &c/) ?? 1 !! 0 }), (0, 1), 'a parameter';
is "axax".subst(/a &b/, "-", :g),  '--',   'in .subst';
my $s = "axax";
$s ~~ s/a &b/-/;
is $s,                             '-ax',  'in s///';
{
    my &*d = /x/;
    is ("ax" ~~ /a &*d/).Str,      'ax',   'a dynamic variable';
}
class A { has &.e = /x/; method m { "ax" ~~ /a &.e/ } }
is A.new.m.Str,                    'ax',   'an accessor';
{
    my $source = 'a &b';
    is ("ax" ~~ /<$source>/).Str,  'ax',   'in a regex from a string';
}

# other values
{
    my &t = my token { x };
    is ("ax" ~~ /a &t/).Str,       'ax',   'a token';
    my $warned;
    {
        my sub g { "z" }
        "ag" ~~ /a &g/;
        is $/.Str,                 'ag',   'a sub is matched as its name';
        CONTROL { when CX::Warn { $warned = .message; .resume } }
    }
    like $warned, /'Sub object coerced to string'/, '... with a warning';
}

# errors
throws-like '"a" ~~ /a &nosuch/', X::Undeclared::Symbols, 'an undeclared name';
throws-like 'class B { has &!b; method m { "a" ~~ /a &!b/ } }', Exception, 'an attribute';

# the syntax tree
is Q｢my &b; /a &b/｣.AST.DEPARSE.contains('&b'), True, 'DEPARSE keeps the variable';
is Q｢my &b = /x/; "ax" ~~ /a &b/｣.AST.EVAL.Str, 'ax', 'the tree runs';

# a conjunction written back from its tree does not turn into a variable
is Q｢"abc" ~~ /a.c & ab./｣.AST.EVAL.Str, 'abc', 'a name behind & in a tree';
is Q｢"abc" ~~ /a.c && ab./｣.AST.EVAL.Str, 'abc', 'a name behind && in a tree';
is Q｢"abc" ~~ /a.c & .bc/｣.AST.EVAL.Str, 'abc', 'a dot behind & in a tree';
