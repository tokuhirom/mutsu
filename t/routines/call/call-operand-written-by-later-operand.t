use Test;

# https://github.com/tokuhirom/mutsu/issues/23322
# A variable operand is passed as its container: a later operand that writes the
# variable is evaluated before the callee or the operator reads it.

plan 57;

my $n;
sub f { $n = 5; 1 }
sub pair($a, $b) { "$a $b" }
sub all-of(*@a) { "@a[]" }
sub reset(&code) { $n = 0; code() }

# A routine that captured the variable writes it.
is reset({ pair($n, f()) }), '5 1', 'positional argument';
is reset({ all-of($n, f()) }), '5 1', 'slurpy argument';
is reset({ join('-', $n, f()) }), '5-1', 'join';
is reset({ max($n, f()) }), 5, 'max';
is reset({ sprintf('%s %s', $n, f()) }), '5 1', 'sprintf';
is reset({ '%s %s'.sprintf($n, f()) }), '5 1', 'method argument';
is reset({ my @a; @a.push($n, f()); @a.Str }), '5 1', 'push';
is reset({ [$n, f()].Str }), '5 1', 'array composer';
is reset({ $n + f() }), 6, 'infix +';
is reset({ $n ~ f() }), '51', 'infix ~';
is reset({ $n + f() + f() }), 7, 'a chain of one operator';
is reset({ "$n {f()}" }), '0 1', 'string interpolation reads each part in turn';

# The operand itself writes the variable.
{ my $x = 0; is $x + $x++, 1, '$x + $x++' }
{ my $x = 0; is $x + ++$x, 2, '$x + ++$x' }
{ my $x = 0; is ++$x + $x, 2, '++$x + $x' }
{ my $x = 1; is $x ~ ($x = 2), '22', 'an assignment' }
{ my $x = 1; is $x ~ ($x += 2), '33', 'a compound assignment' }
{ my $x = 1; is $x ~ ',' ~ ++$x, '1,2', 'an operator that already ran keeps its value' }
{ my $x = 1; $x += $x++; is $x, 3, '$x += $x++' }
{ my int $x = 0; is $x + $x++, 1, 'a native variable' }
{ my Int $x = 0; is pair($x, ++$x), '1 1', 'a typed variable' }
{ my $x = 1; is pair(($x), ($x = 2)), '2 2', 'a parenthesized operand' }
{ my $x = 'ab'; is $x.index(do { $x = 'zzb'; 'b' }), 2, 'an invocant' }
{ my $x = 1; is do { $_ = 1; pair($_, ++$_) }, '2 2', 'the topic' }
{ sub copy($x is copy) { pair($x, ++$x) }; is copy(1), '2 2', 'an "is copy" parameter' }
{ sub native(int $p) { my int $m = $p; $m * ($m = 2) }; is native(5), 4, 'inside a routine' }

# Elements and attributes.
{ my @a = 1, 2; is pair(@a[0], (@a[0] = 9)), '9 9', 'an array element' }
{ my %h = a => 1; is pair(%h<a>, (%h<a> = 9)), '9 9', 'a hash element' }
{ my @a; is pair(@a[3].defined, (@a[0] = 1)) ~ @a.elems, 'False 11', 'reading an element creates none' }
{ my @a = 4, 5, 6; my $i = 0; is @a[$i] ~ @a[$i++] ~ @a[$i], '445', 'a subscript is read at once' }

{ my @a = 1, 2, 3; my $i = 0; is pair(@a[$i], do { $i = 2; 5 }), '1 5', 'a subscript written later still names the first element' }
{ my @a = 1, 2, 3; my $i = 0; my sub step { @a[2] = 7; $i = 2; 5 }; is @a[$i] ~ step(), '15', '... also when a routine writes it' }

class C {
    has $.v = 1;
    method bump { $!v++; 5 }
    method args { pair($!v, self.bump) }
    method sum { $!v + self.bump }
}
is C.new.args, '2 5', 'an attribute argument';
is C.new.sum, 7, 'an attribute operand';

# Expressions that hand out the variable's container (#23342).
{ my $x = 1; is pair($x.item, ($x = 2)), '2 2', '.item' }
{ my $x = 1; is pair($($x), ($x = 2)), '2 2', '$(...)' }
{ my $x = 1; is pair((1 ?? $x !! 0), ($x = 2)), '2 2', '?? !!' }
{ my $x = 1; is pair(($x = 3), ($x = 4)), '4 4', 'an assignment' }
{ my $x = 1; is ($x = 3) + ($x = 4), 8, 'an assignment as an operand' }
{ my $x = 1; is pair(($x += 1), ($x += 1)), '3 3', 'a compound assignment' }
{ my $x = 5; is pair(++$x, ++$x), '6 7', 'a prefix increment answers a value' }
{ my $x = 5; is pair($x++, $x++), '5 6', 'so does a postfix one' }
{ my $x = 1; is ($x xx ($x = 3)).Str, '3 3 3', 'xx' }
is reset({ ($n Z f()).Str }), '5 1', 'Z';
is reset({ ($n X f()).Str }), '5 1', 'X';
is reset({ ($n Z+ f()).Str }), '6', 'Z+';
is reset({ ($n Z f() Z 7).Str }), '5 1 7', 'a chain of Z';
is reset({ $n R- f() }), -4, 'R-';
{ my @a = 1, 2; my $at = 0; is pair(@a[$at + 1], (@a[1] = 9)), '9 9', 'a computed subscript' }
{ my @a = [1, 2],; is pair(@a[0][1], (@a[0][1] = 7)), '7 7', 'a nested element' }
{ my @a = 1, 2; is pair(@a[0, 1], (@a[0] = 5)), '5 2 5', 'a slice' }

# The callee can still write the variable.
{ my $x = 1; my sub inc($a is rw, $b) { $a = $a + 10; $b }; is inc($x, ++$x), 2, 'an "is rw" argument'; is $x, 12, '... is the variable' }
{ my @a = 1, 2; my sub inc($a is rw, $b) { $a = $a + 10 }; inc(@a[0], ++@a[0]); is @a[0], 12, 'an "is rw" element' }

# The output routines.
sub printed(&code) {
    my $out = '';
    my $*OUT = class { method print(*@a) { $out ~= @a.join }; method say(*@a) { $out ~= @a.join ~ "\n" }; method flush { } }.new;
    code();
    $out;
}
is reset({ printed({ print $n, f() }) }), '51', 'print';
is reset({ printed({ say $n, f() }) }).chomp, '51', 'say';
is reset({ printed({ put $n, f() }) }).chomp, '51', 'put';
