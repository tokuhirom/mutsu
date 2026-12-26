use Test;

# Small differences from rakudo that the examples of the documentation showed.

plan 21;

{
    my @lazy = lazy 1, 2, 4 ... 64;
    my @all = eager @lazy;
    nok @all.is-lazy, 'eager reads a lazy array to its end';
    is-deeply @all, [1, 2, 4, 8, 16, 32, 64], '... with every element';
    nok @lazy.is-lazy, '... and the array itself is read';
}

{
    my @rows = [1, 2],;
    is-deeply ([Z] @rows).List, ((1, 2),), '[Z] of one row takes its elements';
    is-deeply ([Z] [[1, 2],]).List, ((1, 2),), '... of a literal array too';
    is-deeply ([X] [[1, 2],]).List, ((1, 2),), '[X] of one row';
    is-deeply ([Z+] [[1, 2],]).List, (3,), '[Z+] of one row';
    is-deeply ([X+] [[1, 2],]).List, (3,), '[X+] of one row';
    is-deeply ([Z=>] [[1, 2],]).List, (1 => 2,), '[Z=>] of one row';
    is-deeply ([Z] [[1, 2], [3, 4]]).List, ((1, 3), (2, 4)), '... two rows are zipped as before';
}

{
    my $mixed = 5 but role { method Str { 'x' } };
    is Int.new($mixed).^name, 'Int', 'Int.new of a mixin makes a plain Int';
    is Int.new($mixed).Str, '5', '... with its value';
    is Int.new(0 but 'a').raku, '0', '... of an allomorphic value too';
}

{
    my %h;
    my $p;
    quietly { %h{$p}{$p}{$p} = 1 }
    is-deeply %h.keys.List, ('',), 'an undefined key of a deep store is the empty string';
    is-deeply %h{''}.keys.List, ('',), '... at the second level';
    is %h{''}{''}{''}, 1, '... and holds the value';
}

{
    my $undefined;
    my @messages;
    {
        my $equal = $undefined eq 'a';
        my $other;
        my $same = $undefined eq $other;
        CONTROL { when CX::Warn { @messages.push: .message.lines[0]; .resume } }
    }
    is @messages.elems, 3, 'eq warns for each undefined operand';
    is @messages.grep(*.contains('$undefined')).elems, 2, '... with the name of the left one';
    is @messages.grep(*.contains('$other')).elems, 1, '... and of the right one';
}

for <next last> -> $word {
    my $error = '';
    { EVAL "for 1..3 \{ $word 42 if 1 \}"; CATCH { default { $error = .message } } }
    ok $error.contains("Calling {$word}(Int) will never work"), "$word with an Int is refused";
}
