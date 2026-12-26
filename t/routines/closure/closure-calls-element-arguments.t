use Test;

# A block that passes an element (`f(@a[$i])`) or a slip of elements to a
# routine called by its name, or to a method. Whether the element's container
# is passed depends on the routine's signature.

plan 32;

sub add($x, $y) { $x + $y }
sub bump($x is rw) { $x += 10 }
sub keep(\x) { x }
class Obj {
    method add($x, $y) { $x + $y }
    method bump($x is rw) { $x += 10; $x }
}
my @a = 1, 2, 3;
my %h = k => 5;
my $o = Obj.new;

{ my &f = -> $i { add($i, @a[$i]) };
  is f(1), 3, 'an array element' for ^2; }
{ my &f = -> $k { add(1, %h{$k}) };
  is f('k'), 6, 'a hash element' for ^2; }
{ my &f = -> @l, $i { add($i, @l[$i]) };
  is f([4, 5], 1), 6, 'an element of a parameter' for ^2; }
{ my &f = -> $i { my @m = 7, 8; add($i, @m[$i]) };
  is f(1), 9, 'an element of a variable of the block' for ^2; }
{ my &f = sub ($i) { $i == 0 ?? 0 !! add($i, @a[$i]) };
  is f(2), 5, 'in a branch of an anonymous sub' for ^2; }
{ my &f = -> $i { $o.add($i, @a[$i]) };
  is f(1), 3, 'a method' for ^2; }

{ my @w = 1, 2;
  my &f = -> $i { bump(@w[$i]); 1 };
  f(0) for ^2;
  is-deeply @w, [21, 2], 'an `is rw` parameter writes the element';
  my &g = -> $i { $o.bump(@w[$i]) };
  is g(1), 12, 'and that of a method';
  is g(1), 22, 'each time';
  is-deeply @w, [21, 22], 'the element has the value'; }
{ my %w;
  my &f = -> $k { bump(%w{$k}); 1 };
  f('n') for ^2;
  is-deeply %w, %(n => 20), 'a new key'; }
{ my &f = -> $i { my @m = 1, 2; bump(@m[$i]); @m[$i] };
  is f(1), 12, 'an element of a variable of the block' for ^2; }
{ my &f = -> $l, $i { bump($l[$i]); $l[$i] };
  is f([1, 2], 1), 12, 'an element of an array in a scalar' for ^2; }
{ my &f = -> $i { keep(@a[$i]) };
  is f(1), 2, 'a sigilless parameter' for ^2; }

{ my &f = { add(|@a[0, 1]) };
  is f(), 3, 'a slip of a slice' for ^2; }
{ my @p = 3, 4;
  my &f = { add(|@p) };
  is f(), 7, 'a slip' for ^2;
  my &g = { $o.add(|@p) };
  is g(), 7, 'a slip to a method' for ^2; }

{ my &f = -> $i { add($i, @a[$i]) };
  my @got;
  for 5, 6 -> $a { @got.push: f(2) }
  is-deeply @got, [5, 5], 'under a loop of the caller'; }
{ sub local() { sub add($x, $y) { $x * $y }; my &f = -> $i { add($i, @a[$i]) }; f(2) }
  is local(), 6, 'the nearer sub of the name' for ^2; }
