# A `.map` over a gather renders and flattens the Seqs its callback returns

When a `.map` over a gather returned another `.map` or `.grep` Seq from its
callback, `.flat`, `.raku` and `.gist` read those nested Seqs as empty:
`(gather { take 1 }).map({ (1, 2, 3).map({ $_ }) }).flat.elems` was `0`, and
`.gist` printed `(())`. The method guard reified nested Seqs before forcing the
outer lazy list, so the nested Seqs did not exist yet. Now the nested read runs
again on the forced list, and the result matches rakudo (`3`, `((1 2 3))`).

This fixes DOM::Tiny `t/065-dom-real-world-table.t` (#21996).
