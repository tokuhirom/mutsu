use Test;

# A closure a nested BEGIN makes captures the scope's static pad container,
# not the container a later entry of the scope makes (ADR-20690 option A).
# Every expected value is rakudo 2026.11's.

plan 11;

{ my $w = 2; BEGIN my &g = { ($w // "u") ~ $_ }; is g(3), 'u3', 'a BEGIN-time sub closes over the static $w' }

{ my $w = 2; BEGIN my $g = { ($w // "u") ~ $_ }; is $g(3), 'u3', 'so does a BEGIN-time block in a scalar' }

{ my $z; BEGIN my $c = { $z }; $z = 3; is $c() // 'static', 'static', 'a run-time assignment does not reach the static container' }

sub g { my $q = 1; BEGIN my &r = { $q }; r() // 'static-sub' }
is g(), 'static-sub', 'a routine scope has a static pad too';

{ my $w = 2; BEGIN $w = 9; my &k = BEGIN { -> { $w } }; is k(), 9, 'a value BEGIN closure sees what an earlier BEGIN wrote' }

sub f { my $x; BEGIN $x = 5; $x // 'undef' }
is f(), 5, 'what a BEGIN writes is the static value';
is f(), 5, '...on every entry';

{
    my @seen;
    for 1..3 {
        my $w;
        BEGIN my $c = { $w = ($w // 0) + 10; $w };
        @seen.push: $w // 'u';
        $c();
    }
    is @seen.join(' '), 'u 10 20', 'each entry starts from the static container the closure writes';
}

{ my $w; BEGIN my $c = ($w = 5); is $w, 5, 'a declaring BEGIN that writes a scope variable sets its static value' }

{
    my @log;
    sub h { my $v; BEGIN { our $set20690 = -> $x { $v = $x } }; @log.push: $v // 'u' }
    h();
    our $set20690;
    $set20690(7);
    h();
    is @log.join(' '), 'u 7', 'a stash closure writes the static container a later entry starts from';
}

{ my Int $t; BEGIN my &tg = { $t }; $t = 4; is tg().^name, 'Int', 'a typed scalar keeps its type object in the static container' }
