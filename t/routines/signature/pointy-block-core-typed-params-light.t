use Test;

# A pointy block whose parameters are typed `Str`, `Int` or `Num` binds an
# exact plain value of that type without the general binder (the light
# closure call); every other argument keeps the general binder's check.

plan 13;

my $h = -> Str $a, Str $b { $a ~ $b };
my $s = '';
$s = $h('x', 'y') for ^250;
is $s, 'xy', 'Str parameters, repeated';

my $add = -> Int $a, Int $b { $a + $b };
my $t = 0;
$t += $add($_, 1) for ^250;
is $t, 31375, 'Int parameters, repeated';
is $add(2**70, 1), 2**70 + 1, 'a big Int';

my $half = -> Num $x { $x / 2 };
is $half(3e0), 1.5e0, 'Num parameter';

throws-like { $h(1, 'y') }, X::TypeCheck::Binding, 'an Int for Str still fails';
throws-like { $add('a', 1) }, X::TypeCheck::Binding, 'a Str for Int still fails';
throws-like { $half(3) }, X::TypeCheck::Binding, 'an Int for Num still fails';
is $add(True, 1), 2, 'a Bool binds to Int through the general binder';
ok $h(<1>, 'y') eq '1y', 'an allomorph binds to Str';

my class MyStr is Str { }
is $h(MyStr.new(value => 'm'), 'n'), 'mn', 'a Str subclass binds';

my $junc = -> Int $a { $a * 2 };
ok $junc(1|2) == 2|4, 'a Junction autothreads over an Int parameter';

my $heur = -> Str $a, Str $b { 1 };
my $sum = 0;
$sum += $heur("$_", 'end') for ^300;
is $sum, 300, 'a body that ignores its typed parameters';
lives-ok { -> Str $a { $a }('ok') }, 'an immediately called block';
