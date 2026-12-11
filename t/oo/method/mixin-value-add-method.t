use v6;
use Test;

# `.^add_method` on a value mixin (`"x" but R`) installs the method on the
# mixin's composition, as rakudo does on its anonymous mixin class (#20956,
# Colorizable).

plan 9;

{
    my $s = "x" but role R1 {};
    $s.^add_method("bar", method { 2 });
    is $s.bar, 2, 'a method added to a value mixin is callable on it';
    my $alias = $s;
    is $alias.bar, 2, 'an alias of the value sees the method';
    ok $s.can("bar"), '.can finds the added method';
    nok "plain".can("bar"), 'the base type does not get the method';
}

{
    role Colorish {
        method colorize(:$fg) { "<$fg>" ~ self ~ "</$fg>" }
        method add-colors {
            for <red green> -> \color {
                unless self.can(color) {
                    self.^add_method: color, method () { self.colorize: :fg(color) }
                }
            }
        }
    }
    my $t = "hi" but Colorish;
    $t.add-colors;
    is $t.red, '<red>hi</red>', 'the added method closes over its loop variable';
    is $t.green, '<green>hi</green>', 'a second added method is its own closure';
    is ~$t, 'hi', 'the value is unchanged';
}

{
    my $n = 5 but role R2 {};
    $n.^add_method("twice", method ($k) { self * 2 + $k });
    is $n.twice(1), 11, 'an added method takes arguments';
    $n.^add_method("named", method (:$by = 0) { self + $by });
    is $n.named(:by(3)), 8, 'an added method takes named arguments';
}
