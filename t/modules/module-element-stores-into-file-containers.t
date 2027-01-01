use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use FileElements;

# A module's routines store into the elements of its file's arrays and hashes,
# called from a program with variables of the same names.

my %h = p => 1;
my @a = 91, 92;
my %oh = p => 2;
my @oa = 93, 94;
my &taken = { %h.raku ~ @a.raku ~ %oh.raku ~ @oa.raku };
my $own = taken;

my @calls =
    plain-hash => { plain-hash 'z' }, plain-array => { plain-array 4 },
    step-hash => { step-hash 'k' }, step-array => { step-array 1 },
    add-hash => { add-hash 'q' }, join-array => { join-array 0 },
    or-hash => { or-hash 'o' }, nil-hash => { nil-hash 'k' },
    typed-hash => { typed-hash 'a', 3 }, typed-hash-dies => { typed-hash 'b', 'str' },
    typed-array => { typed-array 2, 3 }, typed-array-dies => { typed-array 0, 'str' },
    default-hash => { default-hash 'd' }, default-array => { default-array 1 },
    keyed => { keyed 3 }, native => { store-native 1, 5e0 }, native-dies => { store-native 1, 'str' },
    shaped => { shaped 2 }, shaped-dies => { shaped 3 },
    negative-dies => { plain-array -1 },
    our-hash => { our-hash 'z' }, our-array => { our-array 3 },
    own-hash => { own-hash 'z' }, block-array => { block-array 1 },
    nested => { nested 'n' }, recursive => { recursive 5 }, swap => { swap 'x' },
    counted => { counted 'c' }, in-loop => { in-loop };

my @seen = @calls.map: -> (:key($name), :value(&call)) {
    my $last;
    $last = (try call()) // 'none' for ^3;
    my $line = "$name: $last ";
    $line ~= file-state;
    reset-plain;
    $line;
};
my @expected =
    'plain-hash: z k=1 z="z"||||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'plain-array: 4 k=1||||k=1|k=1|[1, 2, 3, Any, 4]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'step-hash: 4 k=4||||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'step-array: 5 k=1||||k=1|k=1|[1, 5, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'add-hash: 6 k=1 q=6||||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'join-array: 1xxx k=1||||k=1|k=1|["1xxx", 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'or-hash: 9 k=1 o=9||||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'nil-hash: Any k=Any||||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'typed-hash: 3 k=1|a=3|||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'typed-hash-dies: none k=1|a=3|||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'typed-array: 3 k=1|a=3|||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'typed-array-dies: none k=1|a=3|||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'default-hash: 7 k=1|a=3|d=7||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'default-array: 8 k=1|a=3|d=7||k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'keyed: Int k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 2e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'native: 5 k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'native-dies: none k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, Any])|[1, 2]',
    'shaped: 2 k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2]',
    'shaped-dies: none k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2]',
    'negative-dies: none k=1|a=3|d=7|3="v"|k=1|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2]',
    'our-hash: 5 k=1|a=3|d=7|3="v"|k=1 z=5|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2]',
    'our-array: 5 k=1|a=3|d=7|3="v"|k=1 z=5|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'own-hash: 2 k=1|a=3|d=7|3="v"|k=1 z=5|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'block-array: 2 k=1|a=3|d=7|3="v"|k=1 z=5|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'nested: n k=1 n="n"|a=3|d=7|3="v"|k=1 z=5|k=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'recursive: 0 k=1|a=3|d=7|3="v"|k=1 z=5|k=1|[0, 1, 2, 3, 4, 5]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'swap: 2 k=1|a=3|d=7|3="v"|k=1 z=5|s=1 x=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'counted: 5 c=1 k=1|a=3|d=7|3="v"|k=1 z=5|s=1 x=1|[1, 2, 3]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]',
    'in-loop: 0,2,4 k=1|a=3|d=7|3="v"|k=1 z=5|s=1 x=1|[0, 2, 4]|Array[Int].new(1, 2, 3)|[8, 8]|array[num].new(1e0, 5e0)|Array.new(:shape(3,), [Any, Any, 2])|[1, 2, Any, 5]';

is @seen[$_], @expected[$_], @calls[$_].key for ^@calls;

for ^300 { step-array 1; plain-hash $_ % 7 }
is step-array(1), 303, 'after 300 calls';
is file-state.split('|')[0], '0=0 1=1 2=2 3=3 4=4 5=5 6=6 k=1', 'the hash after 300 calls';
is taken, $own, "the program's variables are its own";

done-testing;
