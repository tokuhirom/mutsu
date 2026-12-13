use Test;

# A role's BUILD/TWEAK/DESTROY submethods compose into the consuming class at
# the default 6.d revision: an explicit call reaches them, and construction
# still runs each once (#21571, DB's `$db.DESTROY`).

plan 7;

my $tw = 0;
my $b = 0;
my $d = 0;
role R {
    submethod TWEAK { $tw++ }
    submethod BUILD { $b++ }
    submethod DESTROY { $d++ }
}
class C does R {}

my $c = C.new;
is "$tw $b", '1 1', 'construction runs the role TWEAK and BUILD once';
lives-ok { $c.TWEAK }, 'an explicit .TWEAK reaches the role submethod';
lives-ok { $c.DESTROY }, 'an explicit .DESTROY reaches the role submethod';
is "$tw $d", '2 1', 'and runs it';

class D is C {}
D.new;
is "$tw $b", '3 2', 'a subclass of the consumer constructs once more';

role Conn { has $.freed = False; submethod DESTROY { $!freed = True } }
class Mock does Conn {}
my $m = Mock.new;
$m.DESTROY;
ok $m.freed, 'the DB shape: a role DESTROY called on the consuming object';

role P { submethod foo { 'foo' } }
class Q does P {}
is Q.new.foo, 'foo', 'other public submethods still compose';
