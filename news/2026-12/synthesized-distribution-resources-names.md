# A `-I lib` distribution's `meta<resources>` lists names

A module the `-I lib` repository loads belongs to a distribution synthesized
from that directory (#20658). Its `meta<resources>` was the name => path map
`%?RESOURCES` is built from, so Raku::Elements' `$?DISTRIBUTION.meta<resources>.map:
{ .starts-with('groups/') }` met Pairs, and Distribution::Resources::Menu and
SBOM::CycloneDX stored Pairs where they expected Strs. It is now the list of
resource names, as rakudo's synthesized distribution has it; the paths ride
beside the meta, where `%?RESOURCES` reads them (#21440). The synthesizing code
moved to `src/runtime/run_dist_synth.rs`.
