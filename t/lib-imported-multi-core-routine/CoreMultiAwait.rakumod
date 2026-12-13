unit module CoreMultiAwait;

class Fut is export { has $.v }

# Proto-less candidates of core routines: they join CORE's protos.
multi await(Fut $f) is export { "fut " ~ $f.v }
multi sleep(Fut $f) is export { "slept " ~ $f.v }

sub inner-await($x) is export { await($x) }
