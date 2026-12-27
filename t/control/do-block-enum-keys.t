use Test;

# The keys of an enum that a `do` block declares end with the block.

plan 6;

class CC { method x { 5 } }

my $enum = do { my enum Ty (AA => 0, CC => 5); Ty };
is CC.new.x, 5, 'a class of the name of a key is itself again after the block';
is $enum.^name, 'Ty', 'the block gave the enum';

constant Kinds = do { my enum Kinds (AA => 0, CC => 5); Kinds };
is CC.x, 5, 'the same for a block that a constant runs';

is (do { my enum Ty (AA => 0, CC => 5); CC.value }), 5, 'the key is there in the block';
my $closure = do { my enum Ty (AA => 0, CC => 7); -> { CC.value } };
is $closure(), 7, 'and in a closure that leaves the block';
throws-like 'my $t = do { my enum Ty (KK => 0); Ty }; KK', X::Undeclared::Symbols,
    'a key alone is not declared after the block';
