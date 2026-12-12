# The truth of a lazy sequence is a pull

ADR-21132 slice 3 (G3), first part. `.Bool`, `.so` and `.not` on a lazy
`gather` or `.map`/`.grep` pipe were answered by two by-name intercepts in
front of the VM's call-method ops (`try_gather_seq_bool_method` and
`lazy_pipe_truth_answer`), one in each op at a different point, and only for
those two entries.

They are now pulls of the lazy step (ADR-13891), registered on the owners
Rakudo declares them on (`Seq.Bool`, `List.Bool`, `Mu.so`, `Mu.not`), so the
receiver's reported type finds them from every entry, internal dispatch
included. A gather runs to its first `take` and a pipe to its first result,
as Rakudo's `Seq.Bool` asks its iterator for one element. An error the gather
raises before that now propagates instead of being swallowed.
