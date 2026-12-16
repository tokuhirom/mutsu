my $x = 1;
my constant $c = %*ENV<MUTSU_NO_SUCH_VAR> // 7;
my @log;

sub rebind-x($v) { my $new = $v; $x := $new }
sub assign-x($v) { $x = $v }

class MethodReadsFileLexical {
    method rebinding-loop() {
        my @seen;
        for ^4 -> $i {
            @seen.push: $x;
            rebind-x($x + 10) if $i == 1;
        }
        @seen
    }
    method assigning-loop() {
        my @seen;
        for ^4 -> $i {
            @seen.push: $x;
            assign-x($x + 100) if $i == 1;
        }
        @seen
    }
    method constant-loop() {
        my $s = 0;
        $s += $c for ^5;
        $s
    }
    method recurse($n) {
        return $x if $n == 0;
        my $before = $x;
        my $inner = self.recurse($n - 1);
        [$before, $inner, $x]
    }
    method reset() { $x = 1 }
}
