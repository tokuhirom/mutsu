use Test;

# The keys of a `my enum` that an `EVAL` declares end with the `EVAL` (#25444).

plan 20;

sub undeclared($code, $name, $what) {
    throws-like $code, X::Undeclared::Symbols, $what, message => /«$name» .* 'used at line'/;
}

is EVAL('my enum E1 <O P>; O.key'), 'O', 'the EVAL itself has the key';
undeclared 'O', 'O', 'a later EVAL does not';
undeclared 'P.key', 'P', 'as an invocant';
undeclared 'E1', 'E1', 'nor the enum';
throws-like { EVAL 'E1::O' }, Exception, 'nor E1::O', message => /'Could not find symbol'/;
is EVAL('my class O { }; O.^name'), 'O', 'the name is free for a class';
is EVAL('my enum E2 <Q O>; O.value'), 1, 'and for another enum';
is EVAL('my enum E1 <o p>; o.key'), 'o', 'a lowercase key';
undeclared 'o', 'o', 'ends too';

try EVAL 'my enum E3 <R S>; die 5';
undeclared 'R', 'R', 'the keys of an EVAL that died';

my enum Own <A B>;
is EVAL('my enum Other <Z A>; A.value'), 1, 'a key of the EVAL hides the one around it';
is A.value, 0, 'which is back after it';
is EVAL('A.value'), 0, 'also for a later EVAL';
is EVAL('B.value'), 1, 'and a key around the EVAL is seen in it';

is EVAL('my enum E4 <K L>; sub { L.value }')(), 1, 'a routine the EVAL returned keeps its keys';
is EVAL('my enum E5 <M N>; -> { EVAL "N.value" }')(), 1, 'and so does an EVAL in it';
EVAL 'my enum E6 <T U>; module InEval { our sub f { U.value } }; class FromEval { method m { U.value } }';
is InEval::f(), 1, 'an our sub of the EVAL has them';
is EVAL('FromEval.m'), 1, 'and a method of its class';
is EVAL('enum E7 <V W>; W.value'), 1, 'an enum without my';
is EVAL('W.value'), 1, 'stays';
