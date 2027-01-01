# A block that tests `%h{$_}:exists` starts faster

`.grep({ %h{$_}:exists })`, and the same block given to `.map` or `.first`, now
runs without setting up a frame for each call, like a block that reads
`%h{$_}` already did.
