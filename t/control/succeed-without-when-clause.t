use Test;

# `succeed` needs a `when` or `default` body somewhere up the dynamic chain;
# without one it is a catchable `X::ControlFlow` (#23464).

plan 16;

sub refused(&code, $desc) {
    throws-like &code, X::ControlFlow, $desc,
        illegal => 'succeed', enclosing => 'when clause',
        message => 'succeed without when clause';
}

refused { sub f { succeed }; f() }, 'in a routine';
refused { sub f { succeed 3 }; f() }, 'with a value';
refused { do { succeed 5; 6 } }, 'in a `do` block';
refused { given 3 { succeed 4 } }, 'in a `given` that has no clause';
refused { for 1..2 { succeed 3 } }, 'in a `for`';
refused { while 1 { succeed 3 } }, 'in a `while`';
refused { (1, 2).map({ succeed 5; 6 }).eager }, 'in `.map`';
refused { (1, 2).grep({ succeed True }).eager }, 'in `.grep`';
refused { $_ = 1; succeed 3 when 1 }, 'in `STMT when COND`';

is (do given 3 { when 3 { succeed 4; 5 } }), 4, 'in a `when` body';
is (do given 3 { default { succeed 4; 5 } }), 4, 'in a `default` body';
sub leaves { succeed 5 }
is (do given 3 { when 3 { leaves(); 6 } }), 5, 'in a routine called from a `when` body';
is (do given 3 { when 3 { 7 } }), 7, 'a clause that completes needs no other';

my $seen = '';
{ succeed 5; CONTROL { when CX::Succeed { $seen = .^name } } }
is $seen, 'CX::Succeed', 'a `CONTROL` block is offered it';

sub resumed { succeed 5; CONTROL { default { .resume } }; 'on' }
is resumed(), 'on', '... and can resume';

try { die 3; CATCH { default { succeed 5 } } }
pass 'in a `CATCH` clause';
