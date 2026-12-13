use Test;

# BUILDALL walks the MRO least-derived first: at each class it runs that
# class's BUILD and then applies the defaults of that class's own attributes
# (role attributes included) that are still unset. A subclass's BUILD
# therefore sees every parent attribute's default (#21955).

plan 9;

class P1 { has $.a = 5; submethod BUILD() { } }
class C1 is P1 { has $.seen; submethod BUILD() { $!seen = self.a } }
is C1.new.seen, 5, 'a parent with its own BUILD';

class P2 { has $.a = 5 }
class C2 is P2 { has $.seen; submethod BUILD() { $!seen = self.a } }
is C2.new.seen, 5, 'a parent without BUILD';

role R { has $.a = 5 }
class P3 does R { submethod BUILD() { } }
class C3 is P3 { has $.seen; submethod BUILD() { $!seen = self.a } }
is C3.new.seen, 5, 'a role attribute composed into the parent';

class P4 { has $.a = 5; submethod BUILD(:$!a = 3) { } }
class C4 is P4 { has $.seen; submethod BUILD() { $!seen = self.a } }
is C4.new.seen, 3, 'a parent BUILD that sets the attribute wins over its default';

class P5 { has $.a = 5 }
class C5 is P5 {
    has $.b = 7;
    has $.seen-b;
    submethod BUILD() { $!seen-b = $!b }
}
my $c5 = C5.new;
is $c5.seen-b, Any, 'the class’s own default still waits for its BUILD';
is $c5.b, 7, 'and is applied after it';

class P6 { has $.a = 5 }
class C6 is P6 {
    has $.seen;
    method new() { self.bless }
    submethod BUILD() { $!seen = self.a }
}
is C6.new.seen, 5, 'through a custom new and bless';

my @order;
class P7 { has $.a = do { @order.push('P7 default'); 1 } }
class C7 is P7 { submethod BUILD() { @order.push('C7 BUILD') } }
C7.new;
is-deeply @order, ['P7 default', 'C7 BUILD'], 'the parent default runs before the child BUILD';

class P8 { has $.a = 5 }
class C8 is P8 { submethod BUILD() { } }
is C8.new(a => 9).a, 9, 'a parent without BUILD still binds its attribute from the named arguments';
