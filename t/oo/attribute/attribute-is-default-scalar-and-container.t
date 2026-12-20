use Test;

plan 11;

# A class whose only `is default` attributes are scalars: construction must
# still honour those defaults (the container-default pass is skipped).
class OnlyScalar {
    has Bool $.flag is rw is default(False);
    has Str  $.text is rw;
    has Int  $!n is default(7);
    method n { $!n }
    method reset-n { $!n = Nil }
}

my $o = OnlyScalar.new;
is $o.flag, False, 'scalar is default seen at construction';
ok $o.text === Str, 'plain scalar attribute stays a type object';
is $o.n, 7, 'private scalar is default seen';
$o.reset-n;
is $o.n, 7, 'assigning Nil restores the scalar default';
$o.flag = True;
$o.flag = Nil;
is $o.flag, False, 'Nil through the rw accessor restores the default';

# Scalar and container defaults in one class: the container default still
# applies to missing elements.
class Both {
    has Bool $.flag is default(False);
    has @.list is default(42);
    has %.map is default('none');
}

my $b = Both.new;
is $b.flag, False, 'scalar default with container defaults present';
is $b.list[3], 42, 'array element default applies';
is $b.map<x>, 'none', 'hash element default applies';

# A subclass with only a scalar default of its own.
class Parent { has @.items }
class Child is Parent { has Bool $.on is default(True) }
my $c = Child.new;
is $c.on, True, 'child scalar default';

# A method that declares a routine in its body, called repeatedly: the inner
# routine stays lexical to each call.
class Inner {
    method run($x) {
        sub helper($y) { $y * 2 }
        helper($x);
    }
}
my $i = Inner.new;
is $i.run(3), 6, 'inner sub in a method body, first call';
is $i.run(5), 10, 'inner sub in a method body, repeated call';
