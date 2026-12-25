use Test;

# A class that declares `infix:<+=>` for itself below a method using `+=`.

plan 1;

class G {
    method add($b) { my $x = 3; $x += $b; $x }
    multi infix:<+=>(::?CLASS $a, UInt() $b) is export { 'g' }
}
is G.new.add(4), 7, '`+=` in a class that declares one for itself further down';
