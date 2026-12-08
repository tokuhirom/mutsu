use Test;

# Instant / Duration arithmetic with a Str or Bool operand numifies that
# operand and keeps the temporal type (#20562).

plan 8;

my $i = Instant.from-posix(10);
isa-ok $i + "0.5", Instant, 'Instant + Str';
isa-ok "0.5" + $i, Instant, 'Str + Instant';
isa-ok $i - "0.5", Instant, 'Instant - Str';
isa-ok $i + True, Instant, 'Instant + Bool';
is ($i + "0.5").Rat, 20.5, 'the Str is added as a number';
isa-ok Duration.new(3) + "1", Duration, 'Duration + Str';
isa-ok Duration.new(3) - "1", Duration, 'Duration - Str';
isa-ok $i - $i, Duration, 'Instant - Instant is still a Duration';
