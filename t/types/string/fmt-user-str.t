use Test;

# `.fmt` without a format, or with a separator, asks an element's own `Str` and
# warns for an undefined one, as `.fmt($format)` does.

plan 16;

class P { method Str { 'P!' } }

is (P.new, 1).fmt, 'P! 1', 'an element with its own Str, no format';
is (P.new, 1).fmt('%s', ','), 'P!,1', '... with a separator';
is [P.new, [P.new, 2]].fmt, 'P! P! 2', 'a nested list, no format';
is [P.new, [P.new, 2]].fmt('%s', ','), 'P!,P!,2', '... with a separator';
is (P.new, P.new).Seq.fmt('%s', ';'), 'P!;P!', 'a Seq';
is { a => P.new }.fmt, "a\tP!", 'a hash value, no format';
is { a => P.new }.fmt('%s:%s', ','), 'a:P!', '... with a format and a separator';
is (a => P.new).fmt, "a\tP!", 'a Pair';
is (1, (a => P.new)).fmt, "1 a\tP!", 'a Pair in a list';
is set(P.new).fmt('%s', ','), 'P!', 'the element of a Set';

sub warned(&code) {
    my $warnings = 0;
    my $text = do {
        CONTROL { when CX::Warn { $warnings++; .resume } }
        code();
    }
    $text, $warnings
}
is-deeply warned({ (1, Any, 3).fmt }), ('1  3', 1), 'an undefined element is empty and warns';
is-deeply warned({ (1, Any, 3).fmt('%s', '-') }), ('1--3', 1), '... with a separator';
is warned({ { a => Any }.fmt })[0], "a\t", 'an undefined hash value';

is (1, 2).fmt, '1 2', 'plain elements';
is (a => 1, 2).fmt, "a\t1 2", 'a plain Pair in a list';
dies-ok { 5.fmt('%d', '-') }, 'a scalar takes no separator';
