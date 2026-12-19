# ADR-22739 S0 fixture: the trapezoidal step of a numerical-integration rule as
# Math::NIntegrate runs it (#21074, 1D-integrals). Written for this fixture in the same
# shapes: a rule object holding abscissa and weight arrays, a region object that maps a
# unit-interval point into its range and calls the integrand closure, `~~ Numeric:D`
# checks on each value, and accumulation into locals that the method then stores into
# attributes. It measures interpreted method bodies; run it 1-2 s on a release build.
#
#   mutsu benchmarks/spec-tier/trapezoid.raku [N]

class Region {
    has &.integrand is required;
    has $.lo is required;
    has $.hi is required;

    method eval-integrand(@point) {
        my $x = $!lo + ($!hi - $!lo) * @point[0];
        ($!hi - $!lo) * &!integrand($x)
    }

    method split(--> List) {
        my $mid = ($!lo + $!hi) / 2;
        (Region.new(:&!integrand, :$!lo, hi => $mid), Region.new(:&!integrand, lo => $mid, :$!hi))
    }
}

class Rule {
    has @.abscissas;
    has @.weights;
    has @.error-weights;
    has @.last-values;
    has $.integral;
    has $.error;

    method new-trapezoid(Int $points --> Rule) {
        my $n = 2 * $points - 1;
        my $h = 1e0 / ($n - 1);
        my @abscissas = (^$n).map({ $_ * $h });
        my @weights = (^$n).map({ $_ == 0 || $_ == $n - 1 ?? $h / 2 !! $h });
        my @error-weights = (^$n).map({ $_ %% 2 ?? 2 * $h !! 0e0 });
        @error-weights[0] = $h;
        @error-weights[$n - 1] = $h;
        self.bless(:@abscissas, :@weights, :@error-weights)
    }

    method integrate($region) {
        my $integralLocal = 0;
        my $errorLocal = 0;
        my Bool:D $use-error-weights = @!error-weights[0] ~~ Numeric:D;
        @!last-values = [];
        for ^@!abscissas.elems -> $i {
            my @point = @!abscissas[$i] ~~ Numeric:D ?? @!abscissas[$i] !! |@!abscissas[$i];
            my $value = $region.eval-integrand(@point);
            if $value ~~ Numeric:D && !($value.isNaN || $value ~~ Inf | -Inf) {
                @!last-values.push($value);
                $integralLocal += @!weights[$i] * $value;
                $errorLocal += @!error-weights[$i] * $value if $use-error-weights;
            }
        }
        $!integral = $integralLocal;
        $!error = $errorLocal.abs;
        self
    }
}

sub workload(Int $n) {
    my $rule = Rule.new-trapezoid(11);
    my @regions = Region.new(integrand => -> $x { sin($x) ** 2 }, lo => 0e0, hi => 10e0);
    my $total = 0e0;
    # Bisect regions breadth-first, integrating each, the way a global-adaptive strategy does.
    for ^$n {
        my $r = @regions.shift;
        $rule.integrate($r);
        $total += $rule.integral;
        @regions.append: $r.split;
    }
    sprintf("total=%.6f", $total);
}

my $n = (@*ARGS[0] // 6000).Int;
my $warm = %*ENV<BENCH_DET> ?? 0 !! 2;
workload($n) for ^$warm;
my $t0 = now;
my $result = workload($n);
say "bench-section-seconds: {now - $t0}";
say $result;
