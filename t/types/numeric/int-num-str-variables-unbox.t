use Test;

# A native variable stores the native value its initializer or assignment boxes
# and refuses a value that boxes another kind (#23382).

plan 35;

sub refusal(&code) { try code(); $! ?? $!.message !! 'nothing' }

my $int = 3; my $num = 3e0; my $rat = 3.5; my $str = "3"; my $both = <3>;
enum Level <Low High>;
enum Named (First => "one");
class MyInt is Int { }

{
    my int $i = $both;
    is $i.raku, '3', 'an int takes the number of an IntStr';
    my str $s = $both;
    is $s.raku, '"3"', 'a str takes its string';
    my num $n = <3e0>;
    is $n.raku, '3e0', 'a num takes the number of a NumStr';
    my str $e = First;
    is $e.raku, '"one"', 'a str takes the string of an enum value';
    my int $l = High;
    is $l.raku, '1', 'an int takes the number of an enum value';
    my int $t = True;
    is $t.raku, '1', 'and of a Bool';
    my int $m = MyInt.new(5);
    is $m.raku, '5', 'an int takes the number of an instance of an Int subclass';
    my int8 $w = $ = 300;
    is $w, 44, 'a narrow int wraps';
    my uint8 $u = $ = -1;
    is $u, 255, 'an unsigned one too';
}

# declarations
is refusal({ my int $x = $num }), 'This type cannot unbox to a native integer: P6opaque, Num',
    'my int = Num';
is refusal({ my int $x = $rat }), 'This type cannot unbox to a native integer: P6opaque, Rat',
    'my int = Rat';
is refusal({ my int $x = 6 / 2 }), 'This type cannot unbox to a native integer: P6opaque, Rat',
    'my int = a whole Rat';
is refusal({ my int $x = $str }), 'This type cannot unbox to a native integer: P6opaque, Str',
    'my int = Str';
is refusal({ my uint8 $x = $str }),
    'This type cannot unbox to a native unsigned integer: P6opaque, Str', 'my uint8 = Str';
is refusal({ my num $x = $int }), 'This type cannot unbox to a native number: P6opaque, Int',
    'my num = Int';
is refusal({ my num $x = $both }), 'This type cannot unbox to a native number: P6opaque, IntStr',
    'my num = IntStr';
is refusal({ my str $x = $int }), 'This type cannot unbox to a native string: P6opaque, Int',
    'my str = Int';
is refusal({ my str $x = True }), 'This type cannot unbox to a native string: P6opaque, Bool',
    'my str = Bool';
is refusal({ my int $x = Int }), 'Cannot unbox a type object (Int) to int.', 'my int = Int type';
is refusal({ my str $x = Str }), 'Cannot unbox a type object (Str) to a str.', 'my str = Str type';
is refusal({ my num $x = Num }), 'Cannot unbox a type object (Num) to a num.', 'my num = Num type';

# assignments
{
    my int $i = 1; my num $n = 1e0; my str $s = "a";
    is refusal({ $i = $num }), 'This type cannot unbox to a native integer: P6opaque, Num',
        'int = Num';
    is $i, 1, 'the variable keeps its value';
    is refusal({ $n = $int }), 'This type cannot unbox to a native number: P6opaque, Int',
        'num = Int';
    is refusal({ $s = $int }), 'This type cannot unbox to a native string: P6opaque, Int',
        'str = Int';
    is refusal({ $i = $i / 1 }), 'This type cannot unbox to a native integer: P6opaque, Rat',
        'int = its quotient';
    is refusal({ $i /= 2 }), 'This type cannot unbox to a native integer: P6opaque, Rat',
        'int /= Int';
    $s = $both;
    is $s.raku, '"3"', 'str = IntStr';
    $i = $both;
    is $i.raku, '3', 'int = IntStr';
    $n += 1;
    is $n, 2, 'num += Int';
}

# in the frame that declares the variable
my int $own = 1;
try $own = $num;
is $!.message, 'This type cannot unbox to a native integer: P6opaque, Num', 'int = Num, own frame';
my str $text = "";
$text = $both;
is $text.raku, '"3"', 'str = IntStr, own frame';
try $text = $int;
is $!.message, 'This type cannot unbox to a native string: P6opaque, Int', 'str = Int, own frame';

# what a raw routine returns is still in its container
sub same($x is raw) is raw { $x }
my $word = "a";
my str $from-raw = same($word);
is $from-raw, 'a', 'a str initialized with a container';
my int $int-from-raw = same(my $ = 5);
is $int-from-raw, 5, 'an int initialized with a container';
