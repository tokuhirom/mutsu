use Test;

# `.set_value` binds the value, and the reading methods of an Attribute with
# roles mixed in answer as those of a plain one unless a role has its own.

plan 33;

class C { has $.a is rw; has @.l; has int $.n; has $.b }
sub at($name) { C.^attributes.first(*.name eq $name) }
my $a = at('$!a');

sub put($at, $o, $v) { $at.set_value($o, $v) }
sub raw($at, $o, \v) { $at.set_value($o, v) }

{
    my $o = C.new(a => 1);
    $a.set_value($o, 5);
    is $o.a, 5, 'a literal';
    dies-ok { $o.a = 6 }, 'which is bound, not assigned';
    my $v = 7;
    $a.set_value($o, $v);
    is $o.a, 7, 'a variable';
    $v = 8;
    is $o.a, 8, 'is bound as its container';
    $o.a = 9;
    is $v, 9, 'both ways';
    put($a, $o, 3);
    is $o.a, 3, 'a read-only parameter';
    my $w = 10;
    raw($a, $o, $w);
    $w = 11;
    is $o.a, 11, 'a raw parameter passes the container on';
    for ^3 { put($a, $o, $_) }
    is $o.a, 2, 'in a loop';
    $a.set_value($o, $w + 1);
    is $o.a, 12, 'an expression';
    my @x = 1, 2;
    $a.set_value($o, @x);
    push @x, 3;
    is $o.a.elems, 3, 'an array';
    my \five = 5;
    $a.set_value($o, five);
    dies-ok { $o.a = 6 }, 'a term holding a value';
}

{
    my $o = C.new(l => [1, 2]);
    my @n = 4, 5, 6;
    at('@!l').set_value($o, @n);
    is $o.l.join(','), '4,5,6', 'an array attribute';
    @n.push(7);
    is $o.l.elems, 4, 'bound to the array';
    at('$!n').set_value($o, 12);
    is $o.n, 12, 'a native attribute';
}

{
    my $o = C.new;
    my $p := Proxy.new(FETCH => { 5 }, STORE => -> $, $ { });
    $a.set_value($o, $p);
    is $o.a, 5, 'a Proxy';
    my @args = $o, 14;
    $a.set_value(|@args);
    is $o.a, 14, 'a spread argument list';
    my $m = 'set_value';
    $a."$m"($o, 15);
    is $o.a, 15, 'called by name';
}

role Tagged { has $.tag is rw; method label { "L" ~ self.name } }
role Named  { method name { 'own name' } }
role Typed  { has $.package is rw = 'own package' }
role Setter { has $.calls is rw = 0; method set_value(|) { $!calls++; callsame } }

class D { has $.x is rw; has $.y; has $.z; has $.w is rw; has $.v }
sub dt($name) { D.^attributes.first(*.name eq $name) }

{
    my $x = dt('$!x');
    $x does Tagged;
    my $o = D.new(x => 1);
    is $x.name, '$!x', 'a role without the method: .name';
    is $x.get_value($o), 1, '.get_value';
    $x.set_value($o, 2);
    is $o.x, 2, '.set_value';
    my $v = 3;
    $x.set_value($o, $v);
    $v = 4;
    is $o.x, 4, 'binds a container';
    is $x.package.^name, 'D', '.package';
    is $x.label, 'L$!x', 'the role\'s own method calls it';
    is $x.has_accessor, True, '.has_accessor';

    my $y = dt('$!y');
    $y does Named;
    is $y.name, 'own name', 'a role with its own .name';
    is $y.get_value(D.new(y => 6)), 6, 'other methods stay';

    my $z = dt('$!z');
    $z does Typed;
    is $z.package, 'own package', 'a role with an attribute of that name';
    is $z.name, '$!z', 'other methods stay';

    my $w = dt('$!w');
    $w does Setter;
    $w.set_value($o, 21);
    $w.set_value($o, 22);
    is $w.calls, 2, 'a role with its own .set_value';
    is $o.w, 22, 'which calls the built-in one';
}

class E { has $.p; has $.q; has $.r }
{
    my ($p, $q, $r) = E.^attributes;
    sub nm($at) { $at.name }
    is ($p, $q, $r).map({ nm($_) }).join(' '), '$!p $!q $!r', 'plain ones';
    $q does Named;
    is ($p, $q, $r).map({ nm($_) }).join(' '), '$!p own name $!r', 'one site, plain and with a role';
    is E.^attributes.map(*.name).join(' '), '$!p own name $!r', '.map(*.name)';
}
