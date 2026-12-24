use Test;

# An explicit `succeed` leaves the innermost `when`/`default` body, whatever
# loops, blocks and calls lie between the two. A `when` in a loop body still
# ends only that iteration (#23476).

plan 27;

sub in-clause(&code) { do given 1 { when 1 { code(); 'went on' } } }

is (do given 1 { when 1 { for 1..2 { succeed 7 }; 0 } }), 7, '`for`';
is (do given 1 { when 1 { while 1 { succeed 7 }; 0 } }), 7, '`while`';
is (do given 1 { when 1 { loop { succeed 7 }; 0 } }), 7, '`loop`';
is (do given 1 { when 1 { repeat { succeed 7 } while 1; 0 } }), 7, '`repeat`';
is (do given 1 { when 1 { my @a = do for 1..2 { succeed 7 }; 0 } }), 7, '`do for`';
is (do given 1 { when 1 { my $x = do { succeed 7 }; 0 } }), 7, '`do`';
is (do given 1 { when 1 { try { succeed 7 }; 0 } }), 7, '`try`';
is (do given 1 { when 1 { (1, 2).map({ succeed 7 }).eager; 0 } }), 7, '`.map`';
is (do given 1 { when 1 { (1, 2).grep({ succeed 7 }).eager; 0 } }), 7, '`.grep`';
is (do given 1 { when 1 { (1, 2).first({ succeed 7 }); 0 } }), 7, '`.first`';
is (do given 1 { when 1 { (2, 1).sort({ succeed 7 }); 0 } }), 7, '`.sort`';
is (do given 1 { when 1 { given 2 { succeed 7 }; 0 } }), 7, 'a `given` that has no clause';
is (do given 1 { when 1 { succeed 7 when 1; 0 } }), 7, '`STMT when COND`';
is (do given 1 { default { for 1..2 { succeed 7 }; 0 } }), 7, 'from a `default` body';

is in-clause({ for 1..2 { succeed 7 } }), 7, 'a block called from the clause';
sub routine { for 1..2 { succeed 7 } }
is in-clause(&routine), 7, 'a routine';
class C { method m { succeed 7 }; method typed(--> Int) { for 1..2 { succeed 7 }; 1 } }
is in-clause({ C.m }), 7, 'a method';
is in-clause({ C.typed }), 7, 'a method with a return type';
is (do given 1 { when 1 { C.m; 0 }; default { 1 } }), 7, 'a flattened ladder';

is (do given 1 { when 1 { given 2 { when 2 { succeed 7 } }; 8 } }), 8, 'the innermost clause only';
is (do given 1 { when 1 { my @a = do for 1..2 { when 1 { succeed 7 }; $_ }; @a.join(',') } }), '7,2',
    'a clause inside the loop';
is (1, 2, 3).map({ when 2 { for 1..2 { succeed 'x' }; 'y' }; $_ }).join(','), '1,x,3', 'a clause in `.map`';

my @log;
$_ = do given 1 { when 1 { for 1..2 { LEAVE @log.push('leave'); succeed 7 }; 0 } }
is-deeply @log, ['leave'], 'the loop body runs its `LEAVE`';

@log = ();
for 1..2 { LEAVE @log.push('leave'); when 1 { }; @log.push('body') }
is-deeply @log, ['leave', 'body', 'leave'], '... and when a `when` in it matches';
@log = ();
for 1..2 { NEXT @log.push('next'); when 1 { }; @log.push('body') }
is-deeply @log, ['next', 'body', 'next'], '... and its `NEXT`';

is (do given 1 { when 1 { { succeed 7; CONTROL { when CX::Succeed { } } }; 8 } }), 8,
    'a `CONTROL` block can take it';
is (do given 1 { when 1 { { succeed 7; CONTROL { when CX::Next { } } }; 8 } }), 7,
    '... or let it go on';
