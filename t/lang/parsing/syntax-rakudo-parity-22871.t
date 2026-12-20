use Test;

# #22871: a line break before a statement modifier inside the operand of a
# statement prefix (gather/do/once/...) does not end the statement unless the
# operand ends in a block's `}`; rakudo parses each row below.

plan 9;

is-deeply (EVAL "my \@r; given gather take 1\nfor 1 \{ \@r.push: \$_.List }; \@r"), [(1,),],
    'given gather take ... <newline> for ... { }';
is-deeply (EVAL "my \@r; given gather take 1\nfor 1 -> \@c \{ \@r.push: |\@c }; \@r"), [1],
    'given gather take ... <newline> for ... -> @c { }';
is-deeply (EVAL "my \@r; given do 1\nfor 1 \{ \@r.push: \$_ }; \@r"), [(1,),],
    'given do ... <newline> for ... { }';
is-deeply (EVAL "my \@r; for gather take 1\nfor 1 \{ \@r.push: \$_ }; \@r"), [1],
    'for gather take ... <newline> for ... { }';
is (EVAL "my \$r = 'n'; if gather take 1\nfor 1 \{ \$r = 'y' }; \$r"), 'y',
    'if gather take ... <newline> for ... { }';

sub encode-vlq (@raw --> Array()) {
  given flat gather
    take .[^.end].map( * +| 0b10000000 ), .[.end]
  for @raw.map: *.base(2).flip.comb(7).flip.words.map: *.parse-base: 2
  -> @compressed {
    @compressed;
  }
}
is-deeply encode-vlq([0x7f, 0x80, 0x2000]), [127, 129, 0, 192, 0],
    'the exercism variable-length-quantity solution';

# A modifier on the next line still binds to a non-block operand...
is (EVAL "my \$n = 0; once \$n++\nif 0; \$n"), 0, 'once EXPR <newline> if 0';
# ...but a `}` at the end of the line ends the statement.
my @seen;
once { @seen.push: 'once' }
if 0 { @seen.push: 'if' }
is-deeply @seen, ['once'], 'once { } <newline> if ... { } stays two statements';
my @out;
my $x = do { 5 }
for 1, 2 { @out.push: $_ }
is-deeply @out, [1, 2], 'do { } <newline> for ... { } stays two statements';
