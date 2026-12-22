use Test;

# Specialized method bodies (ADR-22739/22989 N0) that read the end of an
# `@!attr` list, call an accessor that is really a method call, and call a
# method at a site the frame never planned. Every call runs often enough for
# the body to specialize; each row checks the answer stays current as the
# object changes. Checked against `raku`.

plan 4;

class Stack {
    has @!items;
    has $.scale = 2;
    method push-item($x) { @!items.push($x); self }
    method top { @!items.tail }
    method first-item { @!items.head }
    method scaled-top { self.top * $!scale }
    method describe($i) { $i %% 2 ?? self.first-item !! self.scaled-top }
}

{
    my $s = Stack.new;
    my $sum = 0;
    for 1..3000 -> $i { $s.push-item($i); $sum += $s.top }
    is $sum, (1..3000).sum, '`@!items.tail` sees every push';
}

{
    my $s = Stack.new;
    my $sum = 0;
    for 1..3000 -> $i { $s.push-item($i); $sum += $s.scaled-top }
    is $sum, 2 * (1..3000).sum, 'a method that calls another method on self';
}

{
    my $s = Stack.new(scale => 3);
    my $sum = 0;
    for 1..3000 -> $i { $s.push-item($i); $sum += $s.describe($i) }
    my $want = [+] (1..3000).map({ $_ %% 2 ?? 1 !! 3 * $_ });
    is $sum, $want, 'calls at sites taken only on some calls';
}

{
    my @s = Stack.new, Stack.new(scale => 5);
    my $sum = 0;
    for 1..3000 -> $i { my $s = @s[$i % 2]; $s.push-item($i); $sum += $s.scaled-top }
    my $want = [+] (1..3000).map({ ($_ % 2 ?? 5 !! 2) * $_ });
    is $sum, $want, 'two receivers with different attributes';
}
