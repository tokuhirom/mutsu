# Blocks with `state` variables are cheaper to call

A block that keeps something between its calls (`-> $a { state $n = 0; $n += $a }`,
`{ state @seen; @seen.push($_); ... }`) no longer needs the full call frame, whether
it is called by hand or by `.map` and `.grep`.
