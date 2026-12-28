use Test;

# An expression that breaks off, or a word that is no key: what rakudo says of
# it (#25208). Checked with rakudo 2026.11 and 2026.12.
plan 78;

# A word is the key of a pair only when the arrow follows on its line.
is-deeply EVAL("(pi\n=> 5)"), Pair.new(pi, 5), 'pi, a newline and => is a pair with the number as the key';
is-deeply EVAL("(Int\n=> 5)"), Pair.new(Int, 5), 'a type is the key';
is-deeply EVAL("(True\n=> 5)"), Pair.new(True, 5), 'True is the key';
is-deeply EVAL("constant c = 3; (c\n=> 5)"), Pair.new(3, 5), 'a constant is the key';
is-deeply EVAL("enum E <p q>; (p\n=> 5)").key.key, 'p', 'an enum value is the key';
is-deeply EVAL("my \$h = \{ pi\n => 2 }; \$h").keys.head, pi.Str, 'the key of a hash composer';
is-deeply EVAL('enum F <r s>; my $h = { F::s => 2 }; $h'), { s => 2 }, 'a qualified name in a hash composer';
is-deeply EVAL("(pi => 5)"), Pair.new('pi', 5), 'on one line the word is the key';
is-deeply EVAL("(pi \t => 5)"), Pair.new('pi', 5), 'with a tab in front of the arrow as well';
is-deeply EVAL("(pi =>\n 5)"), Pair.new('pi', 5), 'the value may stand on the next line';
is-deeply EVAL("('a'\n=> 5)"), Pair.new('a', 5), 'a string takes an arrow on the next line';
is-deeply EVAL("(:a\n=> 5)").value, 5, 'so does a colonpair';

sub refused($code, $message, $name = $code.subst("\n", '␤', :g)) {
    my $lives = try { EVAL $code; True };
    is-deeply $lives ?? 'lives' !! $!.message.lines.map(*.trim-trailing).join('|'), $message, $name;
}

my constant ARROW = 'Preceding context expects a term, but found infix => instead.';
refused "say (a\n=> 5)", ARROW;
refused "say (a-b\n=> 5)", ARROW;
refused "say (if\n=> 5)", ARROW;
refused "sub f \{ 3 }; say (f\n=> 5)", ARROW;

# A pair without a value.
refused $_, ARROW for 'my %h = b => ;', 'my %h = b => ', 'say (b => )', 'say {b => }',
    'f(b => )', 'b =>', 'say b => ';
my constant MISSING = 'Missing required term after infix';
refused $_, MISSING for 'my %h = "b" => ;', 'my %h = 1 => ;', 'f(b=>)', 'my %h = (b) => ;';

# The block of a statement, taken by a name declared nowhere.
sub gobbled($name, $hint = '') {
    "Function '$name' needs parens to avoid gobbling block{$hint}|Missing block (apparently claimed by '$name')"
}
refused "$_ foo \{ }", gobbled('foo') for <if unless while until for given with without>;
refused 'given 1 { when foo { } }', gobbled('foo');
refused 'for foo -> $x { }', gobbled('foo');
refused 'if not foo { }', gobbled('foo');
refused 'if 1 && foo { } else { }', gobbled('foo');
refused 'if Foo { }', gobbled('Foo',
    " (or perhaps it's a class that's not declared or available in this scope?)");
refused 'if foo{ }', 'Missing block (whitespace needed before curlies taken as a hash subscript?)';
lives-ok { EVAL 'sub foo { 1 }; if foo() { }' }, 'a call with parentheses leaves the block alone';

# A number that is no adverb.
refused $_, 'Confused' for 'say "abc" :1', 'my $x = 5 :3', 'say 5 :36<z>', 'my %h; say %h<a> :1', 'my $x = 5 !';

# A parameter.
my constant PARAMETER = 'Malformed parameter';
# The first equals sign starts the default, even next to another equals sign.
my constant EQUAL = 'Preceding context expects a term, but found infix = instead.';
refused $_, EQUAL for 'sub f($a == 3)', 'sub f(:$a == 3) {}', 'sub f(\x == 3) {}',
    'sub f(::T == 3) {}', 'sub f(:a($x) == 3) {}', 'sub f($a = = 3) {}';
refused 'sub f($a === 3) {}', 'Preceding context expects a term, but found infix == instead.';
refused 'sub f($a ==> 3) {}', ARROW;
is-deeply EVAL('sub f($a = 2 == 3) { $a }; f()'), False, 'comparison within a default';
refused $_, PARAMETER for 'sub f($a = ) { }', 'sub f($a =; $b) { }', 'sub f(:$a = ) { }', 'my ($a = ) = 1';
refused 'sub f($a is default(1 +)) { }', MISSING;
refused 'sub f($a is copy(1 +)) { }', MISSING;
refused 'sub f($a) is default(1 +) { }', MISSING;
my constant PLUS = 'Prefix + requires an argument, but no valid term found.'
    ~ '|Did you mean + to be an opening bracket for a declarator block?';
refused 'sub f($a = +) { }', PLUS;
refused 'my %h; %h<a> ++;', PLUS;
refused 'my %h; %h{"a"} ++;', PLUS;
refused 'my %h; say %h{"a"} ++;', PLUS;
refused 'my %h; %h{"a"} --;', PLUS.subst('+', '-', :g);
refused 'if 1 { } ++;', 'Strange text after block (missing semicolon or comma?)';

# Two types.
my constant TYPES = 'Multiple prefix constraints not yet implemented. Sorry.';
refused $_, TYPES for 'my Int Str Num $x', 'my Int Str', 'class A { has Int Str Num $.x }';
refused 'sub f(Int Str Num $x) { }',
    'Num not allowed here; variable list already declared with type Str|Parameter $x may only have one prefix type constraint';
refused 'sub f(Int Str) { }', 'A parameter may only have one prefix type constraint';
refused 'sub f(Int Foo $x) { }', PARAMETER;

# A statement modifier where the right side of an operator belongs.
throws-like 'my $x = 1; $x ++ if 1', X::Undeclared::Symbols, 'if is a routine behind an operator';
throws-like 'my $x = 1; $x * for 1', X::Undeclared::Symbols, 'so is for';
lives-ok { EVAL 'my $x = 1; $x++ if 1' }, 'behind a postfix it is a modifier';
