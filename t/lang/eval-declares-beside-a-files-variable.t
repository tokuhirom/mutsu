use Test;
use MONKEY-SEE-NO-EVAL;

# A variable that an `EVAL` declares is its own: the variable of that name of
# the file around the routine that runs the `EVAL` keeps its value.

plan 31;

my $s = 1;
my @a = 1;
my %v = o => 1;
my &c = { 1 };
sub state-of-file { "$s @a[] %v<o> {%v.elems} {c()}" }

sub check($code, $answer, $what) {
    my $got = EVAL $code;
    is "$got | {state-of-file()}", "$answer | 1 1 1 1 1", $what;
}

check 'my $s = 7; $s++; $s', 8, 'a scalar';
check 'my $s; $s = 4; $s', 4, 'a scalar assigned later';
check 'my $s := 7; $s', 7, 'a bound scalar';
check 'my int $s = 9; $s', 9, 'a native scalar';
check 'my ($s, @a) = 7, 8; "$s @a[]"', '7 8', 'a list of declarations';
check 'my @a = 7, 8; @a.elems', 2, 'an array';
check 'my @a; @a.push: 3; @a[0]', 3, 'an array pushed to';
check 'my @a := [7, 8]; @a.elems', 2, 'a bound array';
check 'my %v = q => 1, r => 2; %v.elems', 2, 'a hash';
check 'my %v := {q => 1, r => 2}; %v.elems', 2, 'a bound hash';
check 'state $s = 9; $s++; $s', 10, 'a state variable';
check 'constant $s = 9; $s', 9, 'a constant';
check 'my &c = { 5 }; c()', 5, 'a code variable';
check 'my &c := { 5 }; c()', 5, 'a bound code variable';
check 'my &c; &c = { 5 }; c()', 5, 'a code variable assigned later';
check 'my &c = { 5 }; &c := { 7 }; c()', 7, 'a code variable bound again';
check 'my &c; 3', 3, 'a code variable without a value';
check 'if 1 { my &c := { 5 }; c() }', 5, 'a code variable of a block';
check 'my $s = 7; sub g { $s++ }; g(); $s', 8, 'a sub of the EVAL writes it';
check 'my $s = 7; my &k = { $s++ }; k(); k(); $s', 9, 'a closure of the EVAL writes it';
check 'my $s = 7; class :: { method g { $s++ } }.g; $s', 8, 'a method of the EVAL writes it';
check 'my @a = 7; sub g { @a.push: 8 }; g; @a.elems', 2, 'a sub of the EVAL writes an array';

{
    my $got = (1, 2).map({ EVAL 'my $s = 9; my @a = 3; $s' }).join;
    is "$got | {state-of-file()}", '99 | 1 1 1 1 1', 'an EVAL of a block';
}

# What the EVAL does not declare is the file's.
sub writes { EVAL '$s = 4; @a = 4, 4; %v<p> = 4; c()' }
is writes(), 1, 'an EVAL reads the code variable of the file';
is state-of-file(), '4 4 4 1 2 1', 'and writes the variables of the file';

# A constant is the `EVAL`'s own as well, for a further `EVAL` in it too.
constant SK = 23;
constant $sk = 23;
sub in-sub($code) { EVAL $code }
is in-sub('constant SK = 28; EVAL("SK") ~ SK'), '2828', 'a constant';
is in-sub('constant \SK = 29; EVAL("SK") ~ SK'), '2929', 'a constant with a backslash';
is in-sub('constant $sk = 28; EVAL(q<$sk>) ~ $sk'), '2828', 'a constant with a sigil';
sub declares-one { constant SK = 31; EVAL 'SK' }
is declares-one(), 31, 'the constant of a sub';
is in-sub('SK') ~ in-sub(q<$sk>), '2323', 'the constants of the file';
is SK ~ $sk, '2323', 'the file itself';
