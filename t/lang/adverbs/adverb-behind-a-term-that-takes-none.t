use Test;

# An adverb belongs to the subscript, the call or the operator in front of it.
# Any other term takes none.

plan 41;

my @refused =
    'say $_ :foo',                     '$_',
    '$_ :foo; 1',                      '$_',
    'say 1, 2 :foo',                   '2',
    'say 1, $_ :foo, 3',               '$_',
    'say (1,2) Z (3,4) :foo',          '(3,4)',
    'say (1,2) X (3,4) :foo',          '(3,4)',
    'my $r = (1 and $_ :foo)',         '$_',
    'my @x = 3; say (@x :foo)',        '@x',
    'my %x; say %x :foo',              '%x',
    'my \x = 3; say (x :foo)',         'x',
    'say (Int :foo)',                  'Int',
    'say ([1] :foo)',                  '[1]',
    'say ({a => 1} :foo)',             '{a => 1}',
    'say (/a/ :foo)',                  '/a/',
    'say "a$_" :foo',                  '"a$_"',
    'say <a b> :foo',                  '<a b>',
    'say (1) :foo',                    '(1)',
    'say (a => 1) :foo',               '(a => 1)',
    'say -> $a { } :foo',              '-> $a { }',
    'my $y = 3 :foo',                  '3',
    'my $y; $y = 3 :foo',              '3',
    'sub f(|) { }; f 3 :foo',          '3',
    'sub f(|) { }; f($_ :foo)',        '$_',
    '42.foo($_ :foo)',                 '$_',
    'say $_ :foo(1)',                  '$_',
    'say $_ :!foo',                    '$_',
    'say 1 ?? 2 !! 3 :foo',            '?? 2 !!',
    'my $y = 1 ?? 2 !! 3 :foo',        '?? 2 !!';
for @refused -> $code, $what {
    throws-like $code, X::Syntax::Adverb, :$what, $code;
}

try EVAL 'say $_ :foo if 1';
is $!.pre, 'say $_ :foo', 'the place is behind the adverb';

# What takes an adverb still does.
sub f(*@a, *%h) { "@a[] %h.keys.sort()" }
class C { method m(*@a, *%h) { "@a[] %h.keys.sort()" } }
my @a = 1, 2;
my %h = a => 1;
is (f :foo), ' foo', 'a call without parentheses';
is (f() :foo), ' foo', 'a call';
is (f 1, :foo :bar), '1 bar foo', 'pairs in a row are arguments';
is (C.m :foo), ' foo', 'a method call';
is (C.m(1) :foo), '1 foo', 'a method call with arguments';
is (@a[0] :exists), True, 'an element of an array';
is (%h<b> :exists), False, 'an element of a hash';
is-deeply [:a :b], [:a, :b], 'pairs in a row in an array';
is-deeply (:a :b), (:a, :b), '... and in a list';
enum Colour «:Red[1, 0] :Green[0, 1]»;
is-deeply Green.value, [0, 1], 'the pairs of an enum';
is ({ 1 if $^a ~~ Int:D })(3), 1, 'the smiley of a type is no adverb';
lives-ok { EVAL "my \$h = \{ a => 1 }\n :foo; 1" }, 'a brace at the end of a line ends the statement';
