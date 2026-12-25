use Test;

# Traits of an enum, a subset and a type in a nested block (#23411).

my @seen;
BEGIN @seen = ();
multi trait_mod:<is>(Mu:U $type, :$noted!) {
    @seen.push: $type.^name => $noted;
}

BEGIN @seen = ();
enum Color is noted <red green>;
BEGIN is-deeply @seen, [Color => True], 'an enum hands itself to trait_mod:<is>';
is green.value, 1, 'and keeps its values';

BEGIN @seen = ();
enum Shade is noted(7) (dark => 5);
enum Tone is noted<x y> <low high>;
BEGIN is-deeply @seen, [Shade => 7, Tone => <x y>], 'with the argument';
is dark.value, 5, 'an enum with a parenthesised list';

BEGIN @seen = ();
sub inner {
    enum Inner is noted <p q>;
    p.value
}
BEGIN is-deeply @seen, [Inner => True], 'an enum in a routine, before the routine runs';
is inner() + inner(), 0, 'the routine runs';

BEGIN @seen = ();
our (@after-class, @after-enum);
{
    subset Small is noted of Int where * < 10;
    class Klass is noted { }
    BEGIN @after-class = @seen.map(*.key);
    role Role is noted { }
    enum Enum is noted <e f>;
    BEGIN @after-enum = @seen.map(*.key);
    ok 3 ~~ Small, 'the subset accepts';
    nok 30 ~~ Small, 'and refuses';
}
BEGIN is-deeply @after-class.List, <Small Klass>, 'a BEGIN after types in a block follows their traits';
BEGIN is-deeply @after-enum.List, <Small Klass Role Enum>, 'in source order';

BEGIN @seen = ();
our $arguments;
for ^3 {
    subset Looped is noted of Int;
    my subset Lexical is noted($arguments++) of Int;
    my enum LexicalEnum is noted <g h>;
}
is-deeply @seen.map(*.key).sort.List, <Lexical LexicalEnum Looped>, 'once per declaration in a loop';
is $arguments, 1, 'the argument is computed once too';

role Labelled { method label { 'mixed' } }
multi trait_mod:<is>(Mu:U $type, :$labelled!) { $type.HOW does Labelled }
multi trait_mod:<is>(Mu:U $type, :$extended!) {
    $type.HOW.add_method($type, 'extra', method { 9 });
}
my @labels;
for ^2 {
    subset LabelledSubset is labelled of Int;
    enum LabelledEnum is labelled <i j>;
    my enum MyLabelledEnum is labelled <k l>;
    @labels.push: $_.HOW.label for LabelledSubset, LabelledEnum, MyLabelledEnum;
}
is-deeply @labels, ['mixed' xx 6], 'what a trait mixes into a type stays on later passes';
{
    class Extended is extended { method own { 1 } }
    is Extended.extra, 9, 'a method the trait adds is there when the block runs';
    is Extended.own, 1, 'beside the declared one';
}

sub refuses(Str $code, $message, $what) {
    try EVAL $code;
    like $!.message, $message, $what;
}
refuses 'enum Unknown is nosuch <a b>',
    /"'Unknown' cannot inherit from 'nosuch' because it is unknown."/,
    'an unknown trait of an enum is refused';
refuses 'enum Based is Int <a b>', /'Base type has already been set for Based'/,
    'and so is a type';

lives-ok { EVAL 'enum Plain is rw is DEPRECATED("x") is implementation-detail <a b>; b' },
    'the core traits are accepted';

done-testing;
