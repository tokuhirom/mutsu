# A single Pair keeps its key type in an object-hash attribute

`C.new(docs => (500 => "x"))` with `has %.docs{Int}` stored the key as the
string `"500"`, so `.docs{500}` found nothing. A single Pair now initializes a
`%` attribute through the same rule as `my %h = 500 => "x"`, which keeps the
original key object. This fixes Smack's `t/middleware/error-document.t` (#21995).
