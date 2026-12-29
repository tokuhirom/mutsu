use Test;

# Parameters typed with a class, a role or an enum of the program, called
# several times each: the first call goes through the general binder, later
# ones through the light path.

my enum Mode <off on auto>;
my enum Level (:low<L>, :high<H>);
my enum Other <x y>;
role Shape { method area { 0 } }
class Circle does Shape { has $.r = 1; method area { $!r * 3 } }
class Square does Shape { has $.s = 2; method area { $!s ** 2 } }
class Disc is Circle { }
class Lazy does Iterable { method iterator { (1, 2).iterator } }
subset Big of Circle where { !.defined || .r > 5 };

sub each-time(&code) { join '|', (code() for ^4) }
sub failure(&code) {
    try { code(); return 'lived' }
    my $expected = $!.?expected;
    $!.^name ~ ' ' ~ ($!.?symbol // '') ~ ' ' ~ ($expected =:= Nil ?? '' !! $expected.^name)
}

# --- positional parameters
{
    sub mode(Mode $m) { $m.key }
    is each-time({ mode(on) }), 'on|on|on|on', 'an enum value';
    is each-time({ mode($_) with auto }), 'auto|auto|auto|auto', 'an enum value in a topic';
    is each-time({ failure { mode(x) } }), ('X::TypeCheck::Binding::Parameter $m Mode' xx 4).join('|'),
        'a value of another enum';
    is each-time({ failure { mode(1) } }), ('X::TypeCheck::Binding::Parameter $m Mode' xx 4).join('|'),
        'the number of an enum value';
    sub any-mode(Mode $m) { $m.defined ?? 'value' !! $m.^name }
    is each-time({ any-mode(Mode) ~ any-mode(off) }), 'Modevalue|Modevalue|Modevalue|Modevalue',
        'the type object of an enum';
    sub defined-mode(Mode:D $m) { $m.key }
    is each-time({ defined-mode(on) }), 'on|on|on|on', 'a value for :D';
    is each-time({ failure({ defined-mode(Mode) }).words[0] }),
        ('X::Parameter::InvalidConcreteness' xx 4).join('|'), 'the type object for :D';
    sub level(Level $l) { $l.value }
    is each-time({ level(high) ~ level(low) }), 'HL|HL|HL|HL', 'a string enum';
    sub shape(Shape $s) { $s.defined ?? $s.area !! $s.^name }
    is each-time({ shape(Circle) ~ shape(Shape) ~ shape(Circle.new) ~ shape(Square) }),
        ('CircleShape3Square' xx 4).join('|'), 'type objects of a role';
    is each-time({ failure { my $t = Mode; shape($t) } }), ('X::TypeCheck::Binding::Parameter $s Shape' xx 4).join('|'),
        'a type object of another type';
    sub def-shape(Shape:D $s) { $s.area }
    is each-time({ failure({ def-shape(Circle) }).words[0] }),
        ('X::Parameter::InvalidConcreteness' xx 4).join('|'), 'a type object for :D of a class';
    is each-time({ def-shape(Disc.new) }), '3|3|3|3', 'a subclass';
}

# --- named parameters
{
    sub named(Circle :$c) { $c.defined ?? $c.r !! $c.^name }
    is each-time({ named() }), 'Circle|Circle|Circle|Circle', 'omitted: the type object';
    is each-time({ named(:c(Circle.new(:r(7)))) }), '7|7|7|7', 'given';
    is each-time({ named(:c(Disc.new)) ~ named(:c(Disc)) ~ named }), '1DiscCircle|1DiscCircle|1DiscCircle|1DiscCircle',
        'a subclass, its type object, none';
    is each-time({ failure { named(:c(Square.new)) } }),
        ('X::TypeCheck::Binding::Parameter $c Circle' xx 4).join('|'), 'another class';
    is each-time({ failure { named(:c(5)) } }),
        ('X::TypeCheck::Binding::Parameter $c Circle' xx 4).join('|'), 'a number';
    is each-time({ named(:c(Square.new), :c(Circle.new(:r(4)))) }), '4|4|4|4', 'the last of two wins';
    is each-time({ failure({ named(:d(1)) }) ne 'lived' }), 'True|True|True|True', 'an unknown name';
    my %h = c => Circle.new(:r(9));
    is each-time({ named(|%h) }), '9|9|9|9', 'out of a hash';
    my $c = Circle.new(:r(8));
    is each-time({ named(:$c) }), '8|8|8|8', 'a variable';
    is each-time({ failure({ named(:c(Nil)) }).words[0] }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'Nil';

    sub need(Circle :$c!) { $c.r }
    is each-time({ need(:c(Circle.new)) }), '1|1|1|1', 'required, given';
    is each-time({ failure({ need(|%()) }) ne 'lived' }), 'True|True|True|True', 'required, omitted';

    sub sure(Circle:D :$c!) { $c.r }
    is each-time({ sure(:c(Circle.new)) }), '1|1|1|1', ':D and required';
    is each-time({ failure({ sure(:c(Circle)) }).words[0] }),
        ('X::Parameter::InvalidConcreteness' xx 4).join('|'), ':D given a type object';

    sub modal($x, Mode :$m = auto) { "$x$m" }
    is each-time({ modal(1) ~ modal(2, :m(off)) ~ modal(3, m => on) }), '1auto2off3on|1auto2off3on|1auto2off3on|1auto2off3on',
        'an enum constant as the default';
    is each-time({ failure { modal(1, :m(y)) } }),
        ('X::TypeCheck::Binding::Parameter $m Mode' xx 4).join('|'), 'another enum';
    sub plain-mode(Mode :$m) { $m.^name ~ $m.defined }
    is each-time({ plain-mode() ~ plain-mode(:m(on)) }), 'ModeFalseModeTrue|ModeFalseModeTrue|ModeFalseModeTrue|ModeFalseModeTrue',
        'an enum without a default';

    sub made(Shape :$s = Square.new(:s(5))) { $s.area }
    is each-time({ made() ~ made(:s(Circle.new)) }), '253|253|253|253', 'a new object as the default';
    sub type-default(Circle :$c = Disc) { $c.^name }
    is each-time({ type-default() }), 'Disc|Disc|Disc|Disc', 'a type object as the default';
    my $kind = Circle;
    sub varying(Shape :$s = $kind.new) { $s.area }
    is (gather for Circle, Disc, Square, Circle, Int, Square { $kind = $_; take (try varying()) // 'died' }).join('|'),
        '3|3|4|3|died|4', 'a default of another class each time';
    sub earlier(Circle $a, Circle :$b = $a) { $b.r }
    is each-time({ earlier(Circle.new(:r(3))) ~ earlier(Circle.new, :b(Circle.new(:r(2)))) }), '32|32|32|32',
        'an earlier parameter as the default';
    sub later-default(Circle :$c = Circle.new(:r(6)), :$r = $c.r) { $r }
    is each-time({ later-default() ~ later-default(:c(Circle.new)) }), '61|61|61|61', 'a default that reads another';

    sub subset-typed(Big :$c) { $c.defined ?? $c.r !! $c.^name }
    is each-time({ subset-typed() ~ subset-typed(:c(Circle.new(:r(6)))) }), 'Circle6|Circle6|Circle6|Circle6', 'a subset';
    is each-time({ failure({ subset-typed(:c(Circle.new)) }).words[0] }),
        ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'refused by the subset';

    sub two(Circle :$a, Mode :$b = on, Shape :$c) { $a.defined ~ $b ~ $c.^name }
    is each-time({ two() ~ two(:c(Square), :b(off)) ~ two(:a(Circle.new)) }),
        ('FalseonShapeFalseoffSquareTrueonShape' xx 4).join('|'), 'several';

    sub copied(Mode :$m is copy = auto) { $m = off if $m eq 'on'; $m.key }
    is each-time({ copied() ~ copied(:m(on)) }), 'autooff|autooff|autooff|autooff', 'is copy';
    sub copy-check(Circle :$c is copy) { $c = 5 }
    is each-time({ failure({ copy-check() }).words[0] }), ('X::TypeCheck::Assignment' xx 4).join('|'), 'is copy keeps its type';
    sub readonly(Circle :$c) { $c = Circle.new }
    is each-time({ failure({ readonly() }).words[0] }), each-time({ failure({ readonly() }).words[0] }), 'read-only';
    ok failure({ readonly() }) ne 'lived', 'a parameter is read-only';

    sub items(Lazy :$l) { my $n = 0; $n++ for $l; $n }
    is each-time({ items(:l(Lazy.new)) }), '1|1|1|1', 'an iterable object is one item';
    my $any = any(Circle.new(:r(1)), Circle.new(:r(2)));
    is join('|', (named(:c($any)).^name for ^4)), 'Junction|Junction|Junction|Junction', 'a junction';
    my $mixed = Circle.new but role { method extra { 1 } };
    sub mixed(Circle :$c) { $c.extra }
    is each-time({ mixed(:c($mixed)) }), '1|1|1|1', 'an object with a role mixed in';
}

# --- the type of the routine's scope, not of the caller's
{
    my class Node { has $.v = 'outer' }
    sub take-node(Node :$n) { $n.defined ?? $n.v !! ($n.new).v }
    sub take-mode(Mode :$m = on) { $m.key }
    sub take-pos(Node $n?) { $n.new.v }
    {
        my class Node { has $.v = 'inner' }
        my enum Mode <red green>;
        is each-time({ take-node() }), 'outer|outer|outer|outer', 'the omitted type is the routine\'s';
        is each-time({ take-pos() }), 'outer|outer|outer|outer', 'also of an optional positional';
        is each-time({ failure({ take-node(:n(Node.new)) }).words[0] }),
            ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'the caller\'s type of the name is refused';
        is each-time({ take-mode() }), 'on|on|on|on', 'an enum constant of the routine\'s scope';
        is each-time({ failure({ take-mode(:m(green)) }).words[0] }),
            ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'the caller\'s enum of the name is refused';
    }
    is each-time({ take-node(:n(Node.new)) }), 'outer|outer|outer|outer', 'and the routine\'s is taken';
}

# --- two routines with types of the same name
{
    my @subs = gather {
        { my enum E <a1 b1>; take sub (E :$e = a1) { $e.key }; take b1 }
        { my enum E <a2 b2>; take sub (E :$e = a2) { $e.key }; take b2 }
    }
    is each-time({ @subs[0]() ~ @subs[2]() ~ @subs[0](:e(@subs[1])) ~ @subs[2](:e(@subs[3])) }),
        ('a1a2b1b2' xx 4).join('|'), 'each its own enum';
    is each-time({ failure({ @subs[0](:e(@subs[3])) }).words[0] }),
        ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'not the other one';
}

# --- in a package
module M {
    our enum Colour <red blue>;
    class Pen { has $.c = red }
    our sub draw(Pen :$p, Colour :$c = blue) { $c.key ~ ($p.defined ?? $p.c !! $p.^name) }
}
is each-time({ M::draw() ~ M::draw(:p(M::Pen.new)) ~ M::draw(:c(M::red)) }),
    ('blueM::PenblueredredM::Pen' xx 4).join('|'), 'types of a package';

# --- a multi
{
    multi pick(Mode $m) { 'mode' }
    multi pick(Other $o) { 'other' }
    multi pick(Circle:U $c) { 'type' }
    multi pick(Circle:D $c) { 'object' }
    is each-time({ pick(on) ~ pick(x) ~ pick(Circle) ~ pick(Circle.new) }),
        ('modeothertypeobject' xx 4).join('|'), 'multi candidates by enum and definedness';
}

# --- closures
{
    my &block = -> Mode $m { $m.key };
    is each-time({ block(on) }), 'on|on|on|on', 'a block';
    is each-time({ failure({ block(x) }).words[0] }), ('X::TypeCheck::Binding::Parameter' xx 4).join('|'), 'a block refuses';
}

done-testing;
