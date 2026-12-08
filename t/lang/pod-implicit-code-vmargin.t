use Test;

# An indented paragraph inside `=begin pod` is an implicit code block unless
# it sits at the *current whitespace*: rakudo's (RakuAST)
# `interpret-implicit-code-blocks` sets that to a nested block's
# `leading-whitespace` -- the indentation of the block's first paragraph once
# its own margin is stripped -- and to each paragraph's own indentation as it
# goes. So an abbreviated `    =head1 X` (text on the same line) starts afresh
# and a following indented paragraph is code, while `    =for head1` with
# its text indented further moves it (roast S26-documentation/04-code.t).

plan 10;

sub shape($block) {
    $block.contents.map({ .^name.subst('Pod::Block::', '') ~ ':' ~ .contents.join('|') }).List
}

=begin pod
A

    =head1 H

    B at the heading's indentation

        C deeper
=end pod
is-deeply shape($=pod[0])[2..*],
    ("Code:B at the heading's indentation\n\n    C deeper",),
    'an abbreviated =head1 with inline text does not move the margin; deeper lines continue the code';

=begin pod
    =head1 H

B zero

    C four
=end pod
is shape($=pod[1])[2], 'Code:C four', 'an indented paragraph after a flush one is code';

=begin pod
    =begin code
    k
    =end code

  A two
=end pod
is shape($=pod[2])[1], 'Code:A two', 'a nested =begin block does not move the outer margin';

=begin pod
    =comment hi

  B two
=end pod
is shape($=pod[3])[1], 'Code:B two', '=comment does not move the margin';

=begin pod
    =head1 x

=head2 y

  C two
=end pod
is shape($=pod[4])[2], 'Code:C two', 'an unindented directive resets the margin to 0';

=begin pod
    =for head1
    x

  D two
=end pod
is shape($=pod[5])[1], 'Code:D two', '=for with its text at the directive indentation';

=begin pod
A
    B
=end pod
is-deeply shape($=pod[6]), ('Para:A B',), 'continuation lines of a paragraph are never code';

=begin pod
This is an ordinary paragraph

    While this is not
    This is a code block

    =head1 Mumble: "mumble"

    Unsurprisingly, this is also a code block
        (with fancy indentation too)

But this is just a text. Again
=end pod
is-deeply shape($=pod[7])[0, 1, 3, 4], (
    'Para:This is an ordinary paragraph',
    "Code:While this is not\nThis is a code block",
    "Code:Unsurprisingly, this is also a code block\n    (with fancy indentation too)",
    'Para:But this is just a text. Again',
), 'roast 04-code.t fixture';

=begin pod
    =for head1
        Heading

    after for head
=end pod
is shape($=pod[8])[1], 'Para:after for head',
    '=for with its text indented further moves the margin';

=begin pod
    =for item
        item

    after for item
=end pod
is shape($=pod[9])[1], 'Code:after for item', 'an item does not move the margin';
