use v6;
use Test;

# The body of a phaser, a module, a class or a role is a block of its own: its
# ENTER phasers run first and its exit phasers when it ends (#23768).

plan 25;

my @log;

BEGIN my @begun;
BEGIN { @begun.push(1); ENTER { @begun.push(2) }; @begun.push(3) }

my $begin = BEGIN { @begun.push(4); ENTER { @begun.push(5) }; 6 };
is $begin, 6, 'the value of a BEGIN term';
is @begun.join, '21354', 'a BEGIN block and a BEGIN term';

BEGIN my @checked;
CHECK { @checked.push(1); ENTER { @checked.push(2) }; @checked.push(3) }
is @checked.join, '213', 'CHECK block';

INIT my @inited;
INIT { @inited.push(1); ENTER @inited.push(2); @inited.push(3) }
is @inited.join, '213', 'INIT block';

{
    LEAVE { @log.push(1); ENTER { @log.push(2) }; @log.push(3) }
    @log.push(0);
}
is @log.join, '0213', 'LEAVE block';

@log = ();
{ ENTER { @log.push(1); ENTER { @log.push(2) }; @log.push(3) }; @log.push(0) }
is @log.join, '2130', 'ENTER block';

@log = ();
module M1 { @log.push(1); my $x = ENTER { @log.push(2); 3 }; @log.push($x) }
is @log.join, '213', 'module body';

@log = ();
module M2 { ENTER { @log.push(2) }; @log.push(1); module N { @log.push(3); ENTER @log.push(4) } }
is @log.join, '2143', 'a module in a module';

@log = ();
module M3 { my $a = 5; ENTER { @log.push($a // 'u') }; @log.push($a) }
is @log.join, 'u5', 'ENTER runs ahead of the initializer in a module';

@log = ();
class C1 { my $a = 5; ENTER { @log.push($a // 'u') }; @log.push($a); method m { $a } }
is @log.join, 'u5', 'and in a class';
is C1.m, 5, 'whose methods see the variable';

BEGIN my @composed;
role R1 { @composed.push(1); ENTER { @composed.push(2) }; @composed.push(3) }
class C2 does R1 { }
is @composed.join, '213', 'role body';

@log = ();
module M4 { @log.push(1); LEAVE @log.push(2); @log.push(3) }
is @log.join, '132', 'LEAVE of a module';

@log = ();
module M5 { LEAVE @log.push('a'); LEAVE @log.push('b'); KEEP @log.push('k'); UNDO @log.push('u'); 1 }
is @log.join, 'kba', 'LEAVE and KEEP run last to first';

@log = ();
module M6 {
    PRE { @log.push(1); True }
    @log.push(0);
    POST { @log.push(2); True }
    @log.push(3);
}
is @log.join, '1032', 'PRE and POST of a module';

module M7 { my $y = 7; our sub g { $y }; our $x = 1; our sub f { $x++ }; LEAVE @log.push($y) }
is M7::g(), 7, 'a routine reads a variable of a module with a LEAVE';
is (M7::f(), M7::f(), $M7::x).join, '123', 'and writes an our variable';

# An ENTER runs before its routine can return.
sub rw-return { ENTER { return-rw 4 }; 5 }
throws-like { rw-return() }, X::ControlFlow::Return, 'return-rw in a routine\'s ENTER';
sub rw-nested { if 1 { ENTER { return-rw 4 }; 5 } }
is rw-nested(), 4, 'return-rw in the ENTER of a block of the routine';

# A phaser block's own CATCH.
@log = ();
sub caught { ENTER { die 4; CATCH { default { @log.push(.message) } } }; 5 }
is caught(), 5, 'the routine goes on after a CATCH in its ENTER';
is @log.join, '4', 'which saw the exception';

@log = ();
sub caught-return { ENTER { return 4; CATCH { default { @log.push(.^name) } } }; 5 }
is caught-return(), 5, 'a refused return is caught there';
is @log.join, 'X::ControlFlow::Return', 'as an exception';

@log = ();
{ LEAVE { die 4; CATCH { default { @log.push('l') } } }; @log.push('b') }
is @log.join, 'bl', 'CATCH in a LEAVE';

@log = ();
for 1..2 { NEXT { die 4; CATCH { default { @log.push('n') } } }; @log.push($_) }
is @log.join, '1n2n', 'CATCH in a NEXT';
