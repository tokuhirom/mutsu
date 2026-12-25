# Loops inside loops in a specialized body (#24087): `while` and `loop { }`
# nested in each other and in a `for`, left by `last`, `next`, `return` and an
# exception, and continued by the frame when an op stops the body part way.
# The TAP is written by hand: a file that loads Test does not enter such a
# body through a direct call.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $desc) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $desc";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

class C {
    has $.k = 4;
    has @.log;
    method id($x) { $x }
    # The end of the inner loop is the end of the outer one.
    method same-end($a, $b) {
        my $i = 0; my $s = 0;
        while $i < $a { $i = $i + 1; my $j = 0; while $j < $b { $j = $j + 1; $s = $s + self.id($i * $j) } }
        $s
    }
    method three($a) {
        my $i = 0; my $s = 0;
        while $i < $a {
            my $j = 0;
            while $j < $i { my $l = 0; while $l < $j { $s = $s + self.id(1); $l = $l + 1 }; $j = $j + 1 }
            $i = $i + 1;
        }
        $s
    }
    method controls($a) {
        my $i = 0; my $s = 0;
        loop {
            $i = $i + 1;
            last if $i > $a;
            next if $i == 3;
            my $j = 0;
            loop {
                $j = $j + 1;
                next if $j == 2;
                last if $j > $!k;
                $s = $s + self.id($i * 10 + $j);
            }
            $s = $s + 1000;
        }
        $s
    }
    # `next` of the outer loop past an inner loop at its end.
    method next-at-end($a) {
        my $i = 0; my $s = 0;
        while $i < $a {
            $i = $i + 1;
            if $i == 2 { $s = $s + 100; next }
            my $j = 0;
            while $j < 2 { $j = $j + 1; $s = $s + self.id($j) }
        }
        $s
    }
    method branch-loop($a) {
        my $i = 0; my $s = 0;
        while $i < $a {
            $i = $i + 1;
            if $i != 2 { my $j = 0; while $j < $i { $j = $j + 1; $s = $s + self.id(1) } }
        }
        $s
    }
    method in-for($a) {
        my $s = 0;
        for ^$a -> $i { my $j = 0; while $j < $i { $j = $j + 1; $s = $s + self.id($i) } }
        $s
    }
    method in-for-list($last) {
        my @l = 1, 2, 3, $last;
        my $s = 0;
        for @l -> $x { my $j = 0; while $j < $x { $j = $j + 1; $s = $s + self.id($x) }; @l[3] = 5 if $x == 3 }
        $s
    }
    method leaves($a) {
        my $i = 0;
        loop { $i = $i + 1; my $j = 0; while $j < 5 { $j = $j + 1; return $i * 10 + $j if self.id($i * $j) == $a }; last if $i > 9 }
        -1
    }
    method dies($a) {
        my $i = 0;
        loop { $i = $i + 1; my $j = 0; while $j < 5 { $j = $j + 1; die "at $i $j" if self.id($i * $j) == $a }; last if $i > 9 }
        -1
    }
    # Ops a specialized body does not have, in the inner loop, between the
    # loops, and in the inner loop's condition.
    method stops-inside($a) {
        my $i = 0; my $s = '';
        while $i < $a { $i = $i + 1; my $j = 0; while $j < 2 { $j = $j + 1; my $t = self.id($j); $s = $s ~ "$i$t".flip ~ ',' }; $s = $s ~ ';' }
        $s
    }
    method stops-between($a) {
        my $i = 0; my $s = 0; my @seen;
        while $i < $a {
            $i = $i + 1;
            my $j = 0;
            while $j < 2 { $j = $j + 1; $s = $s + self.id($j) }
            @seen = |@seen, "$i:$s";
            $j = 0;
            while $j < 2 { $j = $j + 1; $s = $s + self.id($j) }
        }
        @seen.join(' ') ~ " $s"
    }
    method stops-in-condition($a) {
        my $i = 0; my $s = 0;
        while $i < $a { $i = $i + 1; my $j = 0; while self.id($j) < 3 && ("$j".flip ~~ /^\d+$/) { $j = $j + 1; $s = $s + 1 } }
        "$s/$i"
    }
    method called-last($a) {
        my $i = 0; my $s = 0;
        while $i < $a { $i = $i + 1; my $j = 0; while $j < 5 { $j = $j + 1; leave-if($j, 3); $s = $s + 1 }; $s = $s + 100 }
        $s
    }
}
sub leave-if($x, $y) { last if $x == $y }

sub same($method, |c) {
    my $o = C.new;
    my $first = $o."$method"(|c);
    my $wrong = 0;
    for ^600 { $wrong++ unless $o."$method"(|c) eqv $first }
    $wrong ?? "$wrong differ" !! $first
}

say '1..15';
check same('same-end', 3, 4), 60, 'an inner loop at the end of the outer one';
check same('same-end', 3, 0), 0, 'and one that does not run';
check same('three', 6), 20, 'three loops';
check same('controls', 5), 4392, 'next and last of each loop';
check same('next-at-end', 4), 109, 'next past an inner loop at the end';
check same('branch-loop', 4), 8, 'an inner loop in a branch';
check same('in-for', 5), 30, 'a while in a for over a range';
check same('in-for-list', 2), 39, 'a while in a for over an array';
check same('leaves', 12), 34, 'return from the inner loop';
{
    my $o = C.new;
    my %seen;
    for ^600 { try { $o.dies(12); CATCH { default { %seen{.message}++ } } } }
    check %seen.raku, '{"at 3 4" => 600}', 'die from the inner loop';
}
check same('stops-inside', 3), '11,21,;12,22,;13,23,;', 'a stop in the inner loop';
check same('stops-between', 3), '1:3 2:9 3:15 18', 'a stop between inner loops';
check same('stops-in-condition', 3), '9/3', 'a stop in an inner condition';
check same('called-last', 3), 306, 'last raised by a call in the inner loop';

# In a nested sub, over the variables of its routine.
sub words(Str:D $text) {
    my int $len = $text.chars;
    my sub space(Str $c) { $c eq ' ' || $c eq "\t" }
    my sub split-at(Int:D $from) {
        my %seen;
        my int $p = $from;
        my $count = 0;
        loop {
            $p++ while $p < $len && space($text.substr($p, 1));
            last if $p >= $len;
            my int $start = $p;
            $p++ while $p < $len && !space($text.substr($p, 1));
            my $w = $text.substr($start, $p - $start);
            next if $w eq 'skip';
            $count++;
            %seen{$w} = $count unless %seen{$w}:exists;
        }
        [%seen.item, $count, $p]
    }
    my $r;
    $r = split-at($_ % 2) for ^60;
    $r
}
check words(' a b  skip a c  '), [{ :a(1), :b(2), :c(4) }, 4, 16], 'scanning loops in a nested sub';

exit $failed ?? 1 !! 0;
