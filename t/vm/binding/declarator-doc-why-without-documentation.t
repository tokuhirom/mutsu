use Test;

# `.WHY` of something without documentation says so, and is a Nil.
plan 31;

class Plain { has $.v; has @!w; method m { } }

sub text($name) { "Sorry, no documentation is attached to $name." }

ok Plain.WHY ~~ Nil, 'it is a Nil';
nok Plain.WHY.defined, 'and not defined';
is Plain.WHY // 5, 5, 'so // skips it';
is Plain.WHY.^name, 'Nil+{Mu::Suggestion[Plain]}', 'its type name';
is Plain.WHY.gist, text('Plain'), 'the gist of a class';
is Plain.new.WHY.gist, text('Plain'), 'of an object';
is Plain.^lookup('m').WHY.gist, text('m'), 'of a method';
is Plain.^attributes[0].WHY.gist, text('$!v'), 'of an attribute';
ok Plain.WHY.contents === Nil, 'a method of a Pod block is Nil';
{
    my $why = Plain.WHY;
    is $why.gist, text('Plain'), 'a variable keeps it';
}

sub named($x) { }
is &named.WHY.gist, text('named'), 'of a routine';
ok &named.signature.params[0].WHY === Nil, 'a parameter has a plain Nil';
is (sub { }).WHY.gist, text('this nameless sub'), 'of a routine without a name';
is { ; }.WHY.gist, text('this nameless block'), 'of a block';

my @array;
my %hash;
is @array.WHY.gist, text('@array'), 'of an array';
is %hash.WHY.gist, text('%hash'), 'of a hash';

class Named { has $.name }
is Named.new(name => 'xx').WHY.gist, text('xx'), 'an object with a name';
is Named.new(name => '').WHY.gist, text('this nameless named'), 'which may be empty';

is 5.WHY.gist, "Sorry, no documentation is attached to Int. Perhaps it can be found at\n"
    ~ 'https://docs.raku.org/type/Int.html', 'a core type has a link';
is X::AdHoc.WHY.gist, text('X::AdHoc'), 'one with a longer name has none';

enum Bare <p q>;
is p.WHY.gist, text('Bare'), 'a value of an enum is the enum';

#| the documentation
enum Documented <r s>;
is r.WHY, 'the documentation', 'which may be documented';
is s.WHY.^name, 'Pod::Block::Declarator', 'with the same block';
ok s.WHY.WHEREFORE === Documented, 'that belongs to the enum';

#| parent
class Parent { }
class Child is Parent { }
is Parent.new.WHY, 'parent', 'an object has the documentation of its class';
is Child.WHY.gist, text('Child'), 'a subclass does not inherit it';
is (Int but role Q { }).WHY.gist, text('Int+{Q}'), 'nor does a type with a role';
is /a/.WHY.gist, text('this nameless regex'), 'of a regex';
is [1].WHY.gist, text('element'), 'of an array that no variable holds';
{
    my @warnings;
    CONTROL { when CX::Warn { @warnings.push(.message); .resume } }
    is "<{Plain.WHY}>" ~ Plain.WHY, '<>', 'it is the empty string in a string';
    is @warnings.elems, 2, 'with a warning each time';
}
