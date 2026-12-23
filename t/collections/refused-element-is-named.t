use Test;

# A modifying store on an element that has no container names what it refuses:
# `=` names the List, `OP=` and `.=` name the element, `++`/`--` find no
# candidate that takes a value.

sub refusal(&code) {
    code();
    CATCH { default { return .^name ~ ': ' ~ .message.lines[0] } }
    'accepted'
}

my $int-ro = 'X::Assignment::RO: Cannot modify an immutable Int (1)';

{
    my $l = (1, 2);
    is refusal({ $l[0] += 1 }), $int-ro, 'List element, +=';
    is refusal({ $l[0] .= succ }), $int-ro, 'List element, .=';
    like refusal({ $l[0]++ }), /^ 'X::Multi::NoMatch' .* 'postfix:<++>(Int:D)'/, 'List element, postfix ++';
    like refusal({ --$l[0] }), /^ 'X::Multi::NoMatch' .* 'prefix:<-->(Int:D)'/, 'List element, prefix --';
    like refusal({ $l[0] = 5 }), /'immutable List'/, 'List element, =';
    is-deeply $l, $(1, 2), 'the List is unchanged';
}

{
    my %h = a => (1, 2);
    is refusal({ %h<a>[0] += 1 }), $int-ro, 'List in a Hash, +=';
    like refusal({ %h<a>[0] = 1 }), /'immutable List'/, 'List in a Hash, =';
    is-deeply %h<a>, $(1, 2), 'the nested List is unchanged';
}

{
    my $m = Map.new((a => 1));
    is refusal({ $m<a> += 1 }), $int-ro, 'Map value, +=';
    like refusal({ $m<a>++ }), /^ 'X::Multi::NoMatch'/, 'Map value, ++';
    is-deeply $m, Map.new((a => 1)), 'the Map is unchanged';
}

{
    my $r = 1..3;
    is refusal({ $r[0] += 1 }), $int-ro, 'Range element, +=';
    like refusal({ $r[0]++ }), /^ 'X::Multi::NoMatch'/, 'Range element, ++';
}

{
    my $u = 1;
    my $c = \($u, 2);
    $c[0]++;
    is $u, 2, 'a variable in a Capture is still written through';
    like refusal({ $c[1]++ }), /^ 'X::Multi::NoMatch'/, 'a bare value in a Capture, ++';
    is $c[0].VAR.^name, 'Scalar', '.VAR of a Capture element is its container';
}

# A compound assignment to a slice evaluates the subscript once and still
# selects every element it lists.
{
    my @a = 1, 2, 3;
    @a[0, 1] ~= "x";
    is-deeply @a[2], 3, 'slice ~=: the element outside the slice is untouched';
    is @a[0], '1 2x', 'slice ~=: the slice is one operand';

    my @b = 1, 2;
    @b[0, 1] += 1;
    is @b[0], 3, 'slice +=: the sum of the list and 1 goes to the first element';
    nok @b[1].defined, 'slice +=: the second element has nothing left';

    my %h = a => 1, b => 2;
    %h<a b> ~= 1;
    is %h<a>, '1 21', 'hash slice ~=';

    my @c = 1, 2, 3;
    my $i = (1, 0);
    @c[$i] += 5;
    is-deeply @c, [1, 2, 8], 'an itemized list is one index (its length)';
}

done-testing;
