use Test;

# `is-approx` takes `Numeric` parameters, so a Junction argument autothreads:
# one test per eigenstate, as rakudo runs it (#22277, ScaleVec).

plan 4;

is-approx 261.6255653005985e0, 261.625565300598|261.625565300599, 'each eigenstate is close';
is-approx 1e0, 1e0|1e0, 'both eigenstates of an equal pair';
