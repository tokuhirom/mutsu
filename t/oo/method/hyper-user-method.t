use Test;

# A hyper call of a user method without arguments runs, per element, as the
# plain call does: here enough times for its call plan to be recorded.

plan 13;

class P {
    has $.v is rw;
    has @.log;
    method Str { "<$!v>" }
    method up { $!v + 1 }
    method bump { $!v++; self }
    method self-type { self.^name }
    method pair { $!v, $!v }
    method none { }
    method fails { die "bad $!v" }
    method opt($x = 'd') { "$!v$x" }
    multi method m() { 'none' }
    multi method m($x) { "one $x" }
    method set-topic { $_ = 5; $!v }
}
class Q is P { method up { callsame() * 10 } }

my @p = (1..3).map: { P.new(v => $_) };
for ^3 { @p>>.Str }
is @p>>.Str.join, '<1><2><3>', 'a user Str';
is @p».up.join(','), '2,3,4', 'reads an attribute';
is [@p[0], Q.new(v => 2), @p[2]]>>.up.join(','), '2,30,4', 'each element has its own class';
@p>>.bump for ^2;
is @p>>.v.join(','), '3,4,5', 'writes the attribute of the element itself';
ok @p[0].bump === @p[0], 'and leaves the same objects in the array';
is @p>>.self-type.join(','), 'P,P,P', 'self';
is-deeply @p>>.pair.elems, 3, 'a list result stays one element';
is @p>>.none.raku, '(Nil, Nil, Nil)', 'an empty method';
throws-like { @p>>.fails }, X::AdHoc, message => 'bad 4', 'a dying method ends the call';
is @p>>.opt.join(','), '4d,4d,5d', 'a default';
is @p>>.opt('x').join(','), '4x,4x,5x', 'the same method with an argument';
is @p>>.m.join(',') ~ @p>>.m(1).join(','), 'none,none,noneone 1,one 1,one 1', 'a multi method';

with 9 { @p>>.set-topic; is $_, 9, 'the topic of the caller is untouched' }
