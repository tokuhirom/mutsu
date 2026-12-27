# Nested `for` loops in compiled bodies (ADR-22989), and the writes to a
# body's own Array and Hash that such loops make.
use Test;

plan 24;

# Enough calls for the specializing tier to take the method, each compared
# with the same answer.
sub same-each-time(&code, $expect, $name) {
    my @bad = (^300).map(&code).grep({ $_ !eqv $expect });
    ok !@bad, $name or diag "got @bad[0].raku()";
}

class Loops {
    has @.grid = [1, 2, 3], [4, 5], [6];
    has %.h = b => 2, a => 1, c => 3;

    method ranges($n) {
        my $t = 0;
        for ^$n -> $i {
            for $i ..^ $n -> $j {
                for 1 .. $j -> $k { $t = $t + $i * 100 + $j * 10 + $k }
            }
        }
        $t
    }
    method rows() {
        my @out;
        for @!grid -> @row {
            for @row -> $x { @out.push($x * 2) }
            @out.push(-1);
        }
        @out.join(',')
    }
    method same-name($n) {
        my $t = '';
        for ^$n -> $i { $t = $t ~ $i }
        for ^$n -> $i { $t = $t ~ '/' ~ $i }
        for ^$n -> $k { my $i = $k * 2; $t = $t ~ ':' ~ $i; $i = $i + 1; $t = $t ~ $i }
        for ^$n -> $i { $t = $t ~ '.' ~ $i }
        $t
    }
    method shadow($n) {
        my $j = 100;
        my $t = 0;
        for ^$n -> $j { $t = $t + $j }
        for ^$n -> $j {
            for ^2 -> $j { $t = $t + 10 * $j }
            $t = $t + $j;
        }
        "$t $j"
    }
    method leave($n) {
        my @seen;
        for ^$n -> $i {
            next if $i == 1;
            for ^$n -> $j {
                next if $j == 0;
                last if $j == 3;
                @seen.push($i * 10 + $j);
            }
            last if $i == 3;
        }
        @seen.join(' ')
    }
    method kv-inside() {
        my $t = '';
        for @!grid -> @row {
            for @row.kv -> $i, $x { $t = $t ~ "$i=$x;" }
        }
        $t
    }
    method keys-inside($n) {
        my $t = '';
        for ^$n -> $i {
            for %!h.keys.sort -> $k { $t = $t ~ $k ~ $i ~ %!h{$k} }
        }
        $t
    }
    method count($n) {
        my %seen;
        for ^$n -> $i {
            for ^3 -> $j { %seen{$i * $j} += $j; }
        }
        my $t = '';
        for %seen.keys.sort -> $k { $t = $t ~ "$k:%seen{$k} " }
        $t
    }
    method times() {
        my %p;
        for 1 .. 3 -> $i { for 1 .. 3 -> $j { %p{$i} *= $j; } }
        for %p.keys.sort -> $k { return "$k %p{$k}" if $k eq '3' }
    }
    method fill($n) {
        my @p = 0 xx ($n + 1);
        for ^$n -> $i {
            for ^$i -> $j { @p[$i + 1] = @p[$i] + $j }
        }
        @p.join(' ')
    }
    method grows($n) {
        my @p;
        for ^$n -> $i { @p[$i] = $i * $i }
        @p[$n + 1] = 'end';
        @p.elems ~ ' ' ~ @p[$n - 1] ~ ' ' ~ @p[$n].defined
    }
    method push-value($n) {
        my @p;
        my $r = 0;
        for ^$n -> $i { $r = $r + @p.push($i).elems }
        $r
    }
    method replaced() {
        my @a = 1, 2, 3;
        my $t = '';
        for @a -> $x {
            for @a -> $y { $t = $t ~ $y; @a = 7, 8 if $x == 1 && $y == 2 }
            $t = $t ~ '|';
        }
        $t
    }
    method pushes-itself() {
        my @a = 1, 2;
        for @a -> $x { for ^1 -> $i { @a.push($x + 10) if @a < 5 } }
        @a.join(',')
    }
    method while-inside($n) {
        my $t = 0;
        for ^$n -> $i {
            my $k = $i;
            while $k > 0 { for ^$k -> $j { $t = $t + $j }; $k = $k - 1 }
        }
        $t
    }
    method returns($n) {
        for ^$n -> $i { for ^$n -> $j { return "$i $j" if $i * $j == 6 } }
        'none'
    }
    method boom($i) { die 'boom' if $i == 5; $i }
    method dies($n) {
        my $t = 0;
        for ^$n -> $i { for ^$n -> $j { $t = $t + self.boom($i + $j) } }
        $t
    }
    method uninit($n) {
        my $t = '';
        for ^$n -> $i {
            my $x;
            $t = $t ~ ($x // 'none');
            $x = $i;
            for ^1 -> $j { my $y; $t = $t ~ ($y // 'nil'); $y = $x }
        }
        $t
    }
    method repeat($v, $n) { my @a = $v xx $n; @a.raku }
    method rows-kept($n) {
        my @rows;
        for ^$n -> $i { my @r; for ^$i -> $j { @r.push($j) }; @rows.push(@r.join('-')) }
        @rows.join(',')
    }
}

my $o = Loops.new;
same-each-time { $o.ranges(4) }, 3035, 'three nested ranges';
same-each-time { $o.rows }, '2,4,6,-1,8,10,-1,12,-1', 'arrays in an array';
same-each-time { $o.same-name(3) }, '012/0/1/2:01:23:45.0.1.2', 'loops whose variables share a name';
same-each-time { $o.shadow(3) }, '36 100', 'an inner parameter hides an outer variable';
same-each-time { $o.leave(6) }, '1 2 21 22 31 32', '`next` and `last` in both loops';
same-each-time { $o.kv-inside }, '0=1;1=2;2=3;0=4;1=5;0=6;', '`.kv` in a loop';
same-each-time { $o.keys-inside(2) }, 'a01b02c03a11b12c13', '`.keys.sort` in a loop';
same-each-time { $o.count(4) }, '0:3 1:1 2:3 3:1 4:2 6:2 ', '`+=` on absent and present entries';
same-each-time { $o.times }, '3 6', '`*=` starts from 1';
same-each-time { $o.fill(5) }, '0 0 0 1 3 6', '`0 xx $n`, then stores of elements';
same-each-time { $o.grows(4) }, '6 9 False', 'stores past the end';
same-each-time { $o.push-value(4) }, 10, '`push` for its value';
same-each-time { $o.replaced }, '123|78|78|', 'an array assigned while two loops read it';
same-each-time { $o.pushes-itself }, '1,2,11,12,21', 'an array that grows under its loop';
same-each-time { $o.while-inside(5) }, 15, 'a `while` between two `for`s';
same-each-time { $o.returns(5) }, '2 3', '`return` from the inner loop';
same-each-time { (try $o.dies(6)) // $!.message }, 'boom', 'an exception in the inner loop';
same-each-time { $o.uninit(2) }, 'nonenilnonenil', 'a `my` of the body starts anew each time';
same-each-time { $o.repeat(1.5, 3) }, '[1.5, 1.5, 1.5]', '`xx` of a Rat';
same-each-time { $o.repeat('a', 0) }, '[]', '`xx 0`';
same-each-time { $o.repeat('a', -1) }, '[]', '`xx` of a negative count';
same-each-time { $o.repeat((1, 2), 2) }, '[(1, 2), (1, 2)]', '`xx` of a List';
same-each-time { $o.repeat(Any, 2) }, '[Any, Any]', '`xx` of a type object';
same-each-time { $o.rows-kept(4) }, ',0,0-1,0-1-2', 'a fresh array in each iteration';
