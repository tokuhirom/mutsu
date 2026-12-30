use Test;
use MONKEY-TYPING;

# An enum is a class to `augment`: the methods it adds are methods of the
# members and of the type, ahead of those of the type of the values (#25235).

plan 30;

enum Dir <Up Down>;
augment class Dir {
    method opposite { self == Up ?? Down !! Up }
    method both { self!name ~ '/' ~ self.opposite }
    method !name { self.key }
    method fmt { 'own fmt' }
    method add($n, :$times = 1) { self + $n * $times }
}

is Up.opposite, Down, 'a method of the augment on a member';
is Down.opposite.opposite, Down, 'and on its result';
is Up.both, 'Up/Down', 'a private method of the augment';
is Up.fmt, 'own fmt', 'it comes before the method of Int';
is Down.add(2, :times(3)), 7, 'arguments reach it';
is (Up, Down).map(*.opposite).join(','), 'Down,Up', 'called from a block';
is (Up, Down)>>.opposite.join(','), 'Down,Up', 'called by a hyper';
my Dir $d = Down;
is $d.opposite, Up, 'called on a typed variable';
is Dir(1).opposite, Up, 'called on a coerced value';
ok Up.can('opposite'), '.can knows it';
is Dir.^methods.map(*.name).grep('opposite').elems, 1, '.^methods lists it';
is Dir.^mro.map(*.^name).join(' '), 'Dir Int Cool Any Mu', 'the MRO stays';
ok Up ~~ Int, 'a member is still an Int';
is Up.raku, 'Dir::Up', '.raku stays';
is Down.succ, Down, '.succ stays';
is Dir.enums<Down>, 1, '.enums stays';

enum Other <Left Right>;
dies-ok { Left.opposite }, 'another enum does not have it';

module M { enum Size <S L> }
augment class M::Size { method big { self == M::L } }
is M::L.big, True, 'an enum of a module';

enum Text (Hello => 'hi', Bye => 'so long');
augment class Text { method words-in { self.value.words.elems } }
is Bye.words-in, 2, 'an enum of strings';

augment class Any { method any-added { self.^name } }
augment class Str { method str-added { 'str' } }
is Dir.any-added, 'Dir', 'the type of an enum has what Any gets';
is Up.any-added, 'Dir', 'and so has a member';
is Hello.str-added, 'str', 'a member of strings has what Str gets';

enum Deep <Low High>;
augment class Deep {
    method abs { 'own ' ~ callsame }
    method Rat { nextsame }
}
is High.abs, 'own 1', 'callsame reaches the method of Int';
is High.Rat, 1, 'and so does nextsame';

enum Answer <No Yes Maybe>;
augment class Answer { method Bool { self === Yes } }
nok ?Maybe, 'a member is as true as the Bool added to the enum';
is (Maybe ?? 'true' !! 'false'), 'false', 'in a condition';
is (Yes || 5), Yes, 'and as an operand';

throws-like 'class Sub is Dir { }', X::Inheritance::Unsupported,
    'an augmented enum still does not support inheritance';

{
    my class Order { }
    augment class Order { method added { 'class' } }
    my class Sub is Order { }
    is Sub.new.added, 'class', 'a class named as a core enum is a class';
    ok Order.new, 'and its objects are true';
}
