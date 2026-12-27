use v6;
use Test;

# A control statement is a statement: where only a term may stand its keyword
# is the name of a list operator, and `do` turns the statement into a term.

plan 54;

sub listop($code, $word) {
    throws-like { EVAL $code }, X::Comp::Group,
        "$code is refused",
        message => /"Word '$word' interpreted as a listop; please use 'do $word' to introduce the statement control word"/;
}

listop 'my $x = if 1 { 2 }', 'if';
listop 'my $x = unless 0 { 2 }', 'unless';
listop 'my $x = for 1, 2 { 2 }', 'for';
listop 'my $x = given 1 { 2 }', 'given';
listop 'my $x = with 1 { 2 }', 'with';
listop 'my $x = without 1 { 2 }', 'without';
listop 'my $x = when 1 { 2 }', 'when';
listop 'my $x = while 0 { 2 }', 'while';
listop 'my $x = until 1 { 2 }', 'until';
listop 'supply { my $x = whenever Supply.from-list(1) { 2 } }', 'whenever';
listop 'my $x; $x = if 1 { 2 }', 'if';
listop 'my $x := if 1 { 2 }', 'if';
listop 'my ($a, $b) = for 1, 2 { $_ }', 'for';
listop 'my %h; %h<a> = if 1 { 2 }', 'if';
listop 'my %h = (a => if 1 { 2 })', 'if';
listop 'my $x = 1 && if 1 { 2 }', 'if';
listop 'my $x = ~if 1 { 2 }', 'if';
listop 'my $x = !if 1 { 2 }', 'if';
listop "my \$x = # a comment\n  if 1 \{ 2 }", 'if';
listop 'constant X = if 1 { 2 }', 'if';
listop 'class { has $.x = if 1 { 2 } }', 'if';
listop 'sub f($x = if 1 { 2 }) { $x }', 'if';

throws-like { EVAL 'my $x = default { 2 }' }, X::Undeclared::Symbols, 'default';
throws-like { EVAL 'my $x = repeat { 2 } while 0' }, X::Undeclared::Symbols, 'repeat';

# In an argument list the keyword ends the list.
for 'say(if 1 { 2 })', 'say(1, if 1 { 2 })', '"a".substr(if 1 { 2 })', 'say(for 1, 2 { 3 })',
    'my &f = &say; f(with 1 { 2 })', 'say(1 if 1)' -> $code {
    throws-like { EVAL $code }, X::Comp::FailGoal, "$code is refused",
        message => /"Unable to parse expression in argument list; couldn't find final ')'"/;
}

# A statement stands after `do` and the other statement prefixes ...
is (do if 1 { 2 }), 2, 'do if';
my $done = do for 1, 2 { $_ * 2 };
is $done, '2 4', 'do for';
is (gather for 1, 2 { take $_ + 1 }), '2 3', 'gather for';
my @eager = eager for 1, 2 { $_ };
is @eager, '1 2', 'eager for';
my $tried = try if 1 { 2 };
is $tried, 2, 'try if';
my $started = start if 1 { 2 };
is (await $started), 2, 'start if';
my $once = once if 1 { 2 };
is $once, 2, 'once if';
my $quiet = quietly if 1 { 2 };
is $quiet, 2, 'quietly if';
my $begun = BEGIN if 1 { 2 };
is $begun, 2, 'BEGIN if';

# ... and inside brackets, which hold statements.
my $parens = (if 1 { 2 });
is $parens, 2, '(...)';
is [if 1 { 2 }], '2', '[...]';
is (1; if 1 { 2 }), '1 2', 'after a semicolon';
is "a{if 1 { 2 }}b", 'a2b', 'a block in a string';
is $(if 1 { 2 }), 2, '$(...)';
is @(for 1, 2 { $_ }), '1 2', '@(...)';
is (1, 2)[if 1 { 1 }], 2, 'a subscript';
is { if 1 { 2 } }(), 2, 'a block';
is \(if 1 { 2 })[0], 2, 'a capture';
is (for 1, 2 { $_ }).sum, 3, 'a method of it';

# The keyword is an ordinary name as a key, and as a declared routine.
is (if => 1).key, 'if', 'a pair key';
is EVAL('sub if($x) { $x + 1 }; my $x = if 5; $x'), 6, 'a declared sub if';
is EVAL('sub for($x) { $x + 1 }; my $x = for 5; $x'), 6, 'a declared sub for';
is EVAL('sub if($x) { $x + 1 }; my $x = do if 5 { 2 }; $x'), 2, 'do if beside it';
is EVAL('sub if($x) { $x + 1 }; my $x = if(5); $x'), 6, 'called with parentheses';
