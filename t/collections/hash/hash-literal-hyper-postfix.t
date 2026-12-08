use Test;

# A `»` hyper method call in a brace body is a postfix on the term before it,
# not an implicit-topic `.method`, so the braces stay a hash composer
# (DOM::Tiny / Template::Anti via the REA-only ecosystem sweep).

plan 5;

my @a = 1, 2;
isa-ok { a => 1, b => @a».Str }, Hash, '`».method` keeps a hash composer';
isa-ok { a => (1, 2)».Str }, Hash, 'single pair with `».method`';
isa-ok { a => 1, b => @a>>.Str }, Hash, 'the ASCII `>>.` spelling too';
isa-ok { a => .Str }, Block, 'an implicit-topic `.method` still makes a block';

"ab" ~~ /$<tag>=(a)/;
my $made = { type => 'Tag', attr => Hash.new(().grep(*.defined)), parts => $/.list».Str, };
isa-ok $made, Hash, 'a DOM::Tiny-shaped make payload is a Hash';
