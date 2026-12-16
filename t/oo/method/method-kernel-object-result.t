use Test;
class Node {
    has $.parent;
    has $.name;
    method me() { self }
    method up() { $!parent }
    method up-or-me() { $!parent // self }
    method truth() { ?$!parent }
    method pass($x) { $x }
}
class Falsy { method Bool { False } }
class Undef { method defined { False } }
class Holder {
    has $.v;
    method get() { $!v }
    method yes() { $!v ?? 'yes' !! 'no' }
    method def() { $!v.defined ?? 'def' !! 'undef' }
}
my $root = Node.new(name => 'root');
my $kid = Node.new(name => 'kid', parent => $root);
my ($a, $b, $c, $d, $e);
for ^300 {
    $a = $kid.me;
    $b = $kid.up;
    $c = $root.up;
    $d = $kid.pass($root);
    $e = $kid.up-or-me;
}
ok $a === $kid, 'a method returning self returns the invocant';
ok $b === $root, 'a method returning an object attribute returns it';
nok $c.defined, 'an unset attribute reads as undefined';
ok $d === $root, 'a method returning its object parameter returns it';
ok $e === $root, '// on an object attribute';
my $f = Holder.new(v => Falsy.new);
my $u = Holder.new(v => Undef.new);
my ($y, $z, $g);
for ^300 { $y = $f.yes; $z = $u.def; $g = $f.get }
is $y, 'no', 'a truth test on an object asks its own Bool';
is $z, 'undef', '.defined on an object asks its own defined';
isa-ok $g, Falsy, 'the object itself comes back';
my $t;
for ^300 { $t = $kid.truth }
is $t, True, 'prefix ? on an object attribute';
done-testing;
