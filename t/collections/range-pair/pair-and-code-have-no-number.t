use Test;

# A Pair or a block has no `.Numeric`, `.Real` or `.Int`; an operator or a
# numeric routine says so instead of working with 0 (#23320).

plan 61;

sub no-number(&code, $method, $name, :$type = 'Pair') {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    like $message, /^ "Cannot resolve caller $method\($type\:D"/, $name;
}

my $pair = a => 1;
no-number { $pair + 1 },     'Numeric', '+';
no-number { 1 + $pair },     'Numeric', '+ on the right';
no-number { $pair - 1 },     'Numeric', '-';
no-number { $pair * 1 },     'Numeric', '*';
no-number { $pair / 1 },     'Numeric', '/';
no-number { $pair ** 2 },    'Numeric', '**';
no-number { +$pair },        'Numeric', 'prefix +';
no-number { -$pair },        'Numeric', 'prefix -';
no-number { +^$pair },       'Numeric', 'prefix +^';
no-number { $pair == 1 },    'Numeric', '==';
no-number { $pair +& 1 },    'Numeric', '+&';
no-number { $pair gcd 2 },   'Numeric', 'gcd';
no-number { $pair < 1 },     'Real', '<';
no-number { 1 >= $pair },    'Real', '>=';
no-number { $pair <=> 1 },   'Real', '<=>';
no-number { $pair %% 2 },    'Real', '%%';
no-number { $pair mod 2 },   'Real', 'mod';
no-number { $pair div 2 },   'Int', 'div';
no-number { 'a' x $pair },   'Int', 'x';
no-number { [+] $pair, (b => 2) }, 'Numeric', '[+]';
no-number { abs($pair) },    'Numeric', 'abs';
no-number { floor($pair) },  'Numeric', 'floor';
no-number { ceiling($pair) }, 'Numeric', 'ceiling';
no-number { atan2(1, $pair) }, 'Numeric', 'atan2';
no-number { sqrt($pair) },   'sqrt', 'sqrt';
no-number { sin($pair) },    'sin', 'sin';
no-number { exp($pair) },    'exp', 'exp';
no-number { log($pair) },    'log', 'log';
no-number { sign($pair) },   'sign', 'sign';
no-number { {;} %% 2 },      'Real', 'a block with %%', type => 'Block';
no-number { abs({;}) },      'Numeric', 'abs of a block', type => 'Block';
no-number { sqrt({;}) },     'sqrt', 'sqrt of a block', type => 'Block';

throws-like { round($pair) }, X::Coerce::Impossible, 'round coerces its argument';
throws-like { abs(|(a => 1)) }, Exception, 'a named argument is no argument',
    message => /'Too few positionals'/;

# The generic orderings take a Pair.
is-deeply ($pair cmp (b => 2)), Less, 'cmp';
is-deeply ($pair max (b => 2)), (b => 2), 'max';
ok $pair before (b => 2), 'before';
nok $pair eqv (a => 2), 'eqv';

# A path counts as the number its string spells.
is "3".IO + 4, 7, 'a path that spells a number, +';
ok "3".IO < 4, '... <';
ok "3".IO == 3, '... ==';
is -"3".IO, -3, '... prefix -';
is "7".IO div 2, 3, '... div';
is sqrt("16".IO), 4, '... sqrt';
is "9".IO.sqrt, 3, '... the method';
throws-like { "a".IO + 4 + 1 },  X::Str::Numeric, 'a path that spells none, +';
throws-like { ("a".IO < 3).sink }, X::Str::Numeric, '... <';
throws-like { ("a".IO == 3).sink }, X::Str::Numeric, '... ==';
throws-like { -"a".IO },  X::Str::Numeric, '... prefix -';
throws-like { "a".IO +& 1 }, X::Str::Numeric, '... +&';
throws-like { abs("a".IO) }, X::Str::Numeric, '... abs';
throws-like { "a".IO.sqrt }, X::Str::Numeric, '... the method';

# A list or a hash counts as its number of elements.
is sqrt([1, 2, 3, 4]), 2, 'sqrt of an array';
is sqrt({ a => 1 }), 1, 'sqrt of a hash';
is floor([1, 2]), 2, 'floor of an array';
is round([1, 2]), 2, 'round of an array';
is abs([1, 2]), 2, 'abs of an array';

# a Real class that defines its Bridge alone is a number
class Metres is Real {
    has $.v;
    method Bridge { $.v.Num }
}
is sqrt(Metres.new(v => 4)), 2, 'sqrt of a Real class';
is sin(Metres.new(v => 0)), 0, 'sin of a Real class';
is floor(Metres.new(v => 4.5)), 4, 'floor of a Real class';
is round(Metres.new(v => 4)), 4, 'round of a Real class';
