use Test;

# `.list` on a not-yet-run `.map`/`.grep` Seq is a List that reifies from the
# Seq as it is read: a `for` over it interleaves the callback with the loop
# body, a `last` leaves the rest unmapped, and the List keeps what was pulled
# (#21063). Expected answers are rakudo 2026.11's.

plan 11;

sub trace(&code) { my @log; code(@log); @log.join(' ') }

is trace(-> @log { for (1..3).map({ @log.push("m$_"); $_ }).list { @log.push("b$_") } }),
    'm1 b1 m2 b2 m3 b3', 'for over .map(...).list interleaves';

is trace(-> @log {
        sub f(\p) { for p.list { @log.push("b$_") } }
        f((1..3).map({ @log.push("m$_"); $_ }));
    }),
    'm1 b1 m2 b2 m3 b3', 'for over a sigilless parameter\'s .list interleaves';

is trace(-> @log {
        my $s = (1..3).map({ @log.push("m$_"); $_ });
        for $s.list { @log.push("b$_") }
    }),
    'm1 b1 m2 b2 m3 b3', 'for over a variable\'s .list interleaves';

is trace(-> @log {
        my $l = (1..3).map({ @log.push("m$_"); $_ * 2 }).list;
        @log.push('x');
        for @$l { @log.push("b$_") }
    }),
    'x m1 b2 m2 b4 m3 b6', '.list itself runs nothing; a later loop pulls it';

is trace(-> @log { for (1..4).grep({ @log.push("g$_"); $_ %% 2 }).list { @log.push("b$_") } }),
    'g1 g2 b2 g3 g4 b4', '.grep(...).list interleaves too';

my @log;
my $l = (1..5).map({ @log.push("m$_"); $_ }).list;
for @$l { @log.push("b$_"); last if $_ == 2 }
is @log.join(' '), 'm1 b1 m2 b2', 'last leaves the rest unmapped';
is-deeply $l, (1, 2, 3, 4, 5), 'the List still holds every element';
is @log.join(' '), 'm1 b1 m2 b2 m3 m4 m5', 'reading the rest maps the rest once';

my $r = (1..3).map(* * 10).list;
is-deeply (for @$r { $_ }), (10, 20, 30), 'the List can be iterated again';

my $u = (1..3).map({ $_ });
$u.list;
throws-like { $u.List }, X::Seq::Consumed, '.list consumes the Seq';

my @collected = (for <fee foo> -> $f { <foo>.grep({ $_ eq $f }).list });
is-deeply @collected, [(), ("foo",)], 'collected .grep(...).list Lists compare by their elements';
