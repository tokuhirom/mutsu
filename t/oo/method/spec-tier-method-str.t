use Test;

# `.Str` in a hot method that runs compiled (ADR-22739): a string's is the
# string, an object's own `method Str` is called.

plan 11;

class Field {
    has $.text is rw;
    method Str { $!text }
}
class Loud is Field { method Str { callsame() ~ '!' } }
class Plain { has $.x; }
class Reader {
    has $.hits = 0;
    method same($a, $b) { $!hits++; $a.Str eq $b.Str }
    method text($a) { $!hits++; $a.Str }
}

my $r = Reader.new;
my $f = Field.new(text => 'ab');
my $n = 0;
$n++ if $r.same($f, 'ab') for ^3000;
is $n, 3000, 'an object and a string';
is $r.hits, 3000, '... once per call';
nok $r.same($f, 'x'), '... and a mismatch';
$f.text = 'cd';
ok $r.same('cd', $f), 'the attribute is read at the call';

is $r.text('s'), 's', 'a string' for ^1;
$r.text($f) for ^2000;
is $r.text($f), 'cd', 'the own method answers';
is $r.text(Loud.new(text => 'q')), 'q!', 'a subclass method answers';
is $r.text(42), '42', 'an Int';
is $r.text((1, 2)), '1 2', 'a list';
ok $r.text(Plain.new(x => 1)).starts-with('Plain<'), 'an object without a Str method';

my $reads = 0;
my @p;
@p[0] := Proxy.new(FETCH => method { $reads++; 'px' }, STORE => method ($v) { });
is $r.text(@p), 'px', 'a list holding a Proxy renders what it fetches';
