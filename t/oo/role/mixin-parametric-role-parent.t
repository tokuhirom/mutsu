use Test;

# `.^mixin` of a parameterized role keeps the role's own parents (#20753).

plan 9;

role RP[::T] is Hash { method t { T } }
role RS[::T] is Hash[Int, Str] { }
role R is Hash { }
class Y { }
class Z { }

is Y.^mixin(RP[Int]).^mro.map(*.^name).join(' '),
    'Y+{RP[Int]} Y Hash Map Cool Any Mu',
    '^mixin of a parametric role inherits its is-Hash parent';
is (Z but RP[Int]).^mro.map(*.^name).join(' '),
    'Z+{RP[Int]} Z Hash Map Cool Any Mu',
    'a type-object `but` lists the mixin class once';
is Y.^mixin(R).^mro.map(*.^name).join(' '),
    'Y+{R} Y Hash Map Cool Any Mu',
    '^mixin of a plain role lists the mixin class once';
is Y.^mixin(RS[Int]).^mro.map(*.^name).join(' '),
    'Y+{RS[Int]} Y Hash[Int,Str] Hash Map Cool Any Mu',
    'a parameterized Hash parent brings its whole chain';

my $o = Y.^mixin(RP[Int]).new;
is $o.^mro.map(*.^name).join(' '),
    'Y+{RP[Int]} Y Hash Map Cool Any Mu',
    '.new on the mixin type object builds that class';
is $o.t, Int, 'the role is composed with its argument';
$o<a> = 1;
is $o<a>, 1, 'the instance is a Hash';

class S {
    my role TS[::TV] is Hash[Int, Str] {
        method put($k) { self.BIND-KEY: $k, 42; self }
    }
    method ^parameterize(Mu:U \this, Mu \T) {
        my $type := this.^mixin: TS[T];
        $type.^set_name: this.^name ~ '[' ~ T.^name ~ ']';
        $type
    }
}
class C { has S[Int] $.s .= new }
my $c = C.new;
is $c.s.WHAT.^name, 'S[Int]', 'a renamed mixin class names its instances';
is $c.s.put('k')<k>, 42, 'a ^parameterize mixin is a Hash subclass';
