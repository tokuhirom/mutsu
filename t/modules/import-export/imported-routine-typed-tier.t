use Test;
use lib 't/lib';
use ImpTyped;
my $counter = 1;
my $label = 'script';
sub helper($a) { "script-helper $a" }
sub infix:<plus-op>($a, $b) { "script-op" }
sub collect(&f, *@a) { my @r; for @a -> $x { @r.push(f($x)) }; @r.join('|') }
my @o; @o.push(outer-label($_)) for ^3; is @o.join('|'), 'module 0|module 1|module 2', 'only: outer lexical';
my @b; @b.push(bump($_)) for 1..3; is @b.join('|'), '101|103|106', 'only: writes outer lexical'; is $counter, 1, 'script lexical untouched';
my @h; @h.push(calls-helper($_)) for ^3; is @h.join('|'), 'module-helper 0|module-helper 1|module-helper 2', 'only: private helper';
my @w; for 1, 'a', 2, 'b' -> $x { @w.push(which($x)) }; is @w.join('|'), 'module-int 1|module-str a|module-int 2|module-str b', 'multi';
my @l; for 1, 'a', 2, 'b' -> $x { @l.push(wlabel($x)) }; is @l.join('|'), 'module int 1|module str a|module int 2|module str b', 'multi: outer lexical';
my @wh; for 1, 'a', 2, 'b' -> $x { @wh.push(whelp($x)) }; is @wh.join('|'), 'module-helper 1|module-helper 1|module-helper 2|module-helper 1', 'multi: private helper';
my @c; @c.push(chain($_)) for ^3; is @c.join('|'), 'int(any 0)|int(any 1)|int(any 2)', 'multi: callsame';
my @q; @q.push(where-pick($_)) for 3, 7, 4, 9; is @q.join('|'), 'small 3|big 7|small 4|big 9', 'multi: where';
my @i; for 1, 'ab', 2 -> $x { @i.push(in-op($x)) }; is @i.join('|'), 'mod-op 2|mod-op 3|mod-op 3', 'multi: module operator';
my @n; @n.push(who($_)) for ^3; is @n.join('|'), 'who ImpTyped 0|who ImpTyped 1|who ImpTyped 2', 'routine and package';
{
    my proto sub which($) {*}
    multi sub which(Int:D $a) { "inner-int $a" }
    my @x; for 1, 2 -> $x { @x.push(which($x)) }; is @x.join('|'), 'inner-int 1|inner-int 2', 'a block multi shadows';
}
is which(5), 'module-int 5', 'and the import is back after the block';
for ^3 { try boom($_); is $!.message, "boom $_", "dies $_" }
my $w = 0;
my $handle = &outer-label.wrap(-> |c { $w++; callsame });
my @z; @z.push(outer-label($_)) for ^2; is "$w @z[]", '2 module 0 module 1', 'wrapped import';
&outer-label.unwrap($handle);
is outer-label(7), 'module 7', 'unwrapped';
done-testing;
