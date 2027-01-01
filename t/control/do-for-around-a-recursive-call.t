use Test;

# A `do for` collects what the recursive call in its body returns, also when the
# callee ends in a clause whose value is a variable: that is the variable of the
# callee, not the one of the same name here.

plan 16;

# A `succeed` anywhere makes a clause watch for one that a routine raises.
sub leaves { succeed 5 }

sub walk($value) {
    given $value {
        when Hash { do for $value.kv -> $k, $v { $k => walk($v) } }
        when List { do for $value.list { walk($_) } }
        default { $value }
    }
}
is walk({ n => 1 }).raku, (:n(1),).raku, 'a pair in the body';
is walk([1, 2]).raku, (1, 2).raku, 'the call alone';
is walk({ n => [1, 2] }).raku, (n => (1, 2),).raku, 'two levels';
is walk([[1, 2], [3, [4]]]).raku, ((1, 2), (3, (4,))).raku, 'nested lists';
is walk(7), 7, 'no recursion';

sub copy(:$value) {
    given $value {
        when Hash { Hash.new: do for $value.kv -> $k, $v { $k => copy(value => $v) } }
        when List { Array.new: $value.map({ copy(value => $_) }) }
        default { $value }
    }
}
is copy(value => { name => "Fred" }).raku, { name => "Fred" }.raku, 'the list as an argument';
is copy(value => { a => { b => 1 } }).raku, { a => { b => 1 } }.raku, 'a hash in a hash';

sub up($value) {
    given $value {
        when Hash { my @a = do for 1, 2 { up($_) + 1 }; @a }
        default { $value }
    }
}
is up({ n => 1 }), [2, 3], 'an expression with the call';

sub typed($value is copy) {
    given $value {
        when Hash { my @a = do for 1, 2 { typed($_) }; $value = 9; (@a, $value) }
        when Int { $value++; $value }
    }
}
is typed({ n => 1 }).raku, ([2, 3], 9).raku, 'a variable that both frames change';

sub branch($value) {
    given $value {
        when Hash { do for 1, 2 { if $_ == 1 { branch($_) } else { branch(3) } } }
        default { $value }
    }
}
is branch({ n => 1 }), (1, 3), 'in a branch of the body';

sub loops($value) {
    given $value {
        when Hash { my $i = 0; my @a = do while $i++ < 2 { loops($i) }; @a }
        default { $value }
    }
}
is loops({ n => 1 }), [1, 2], '`do while`';

class Tree {
    method fold($value) {
        given $value {
            when List { [+] do for $value.list { self.fold($_) } }
            default { $value }
        }
    }
}
is Tree.fold([1, [2, 3], [[4]]]), 10, 'a method';

my &anon = -> $value { given $value { when List { (do for $value.list { anon($_) }).List } ; default { $value } } };
is anon([1, [2, 3]]).raku, (1, (2, 3)).raku, 'a pointy block';

multi sub pick-one(Hash $value) { given $value { when Hash { do for 1 { pick-one(5) } } } }
multi sub pick-one(Int $value) { given $value { default { $value } } }
is pick-one({ n => 1 }), (5,), 'multis';

sub with-topic($value) { with $value { when Hash { do for 1 { with-topic(6) } }; default { $value } } }
is with-topic({ n => 1 }), (6,), '`with` in place of `given`';

is EVAL(q[sub w($v) { given $v { when Hash { do for 1 { w(2) } }; default { $v } } }; w({ n => 1 })]),
    (2,), 'in an EVAL';
