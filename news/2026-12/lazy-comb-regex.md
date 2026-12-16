# `Str.comb(Regex)` finds its matches as they are pulled

`("a" x 2_000_000).comb(/a/).head(2)` used to find all two million matches
before `.head` took two: 0.26 s on a release build, against rakudo's 0.013 s.
A comb of a long subject (4 KB or more) by a regex that runs no code now
returns a Seq whose iterator resumes the regex scan at each pull, so the same
line takes 0.006 s. `.head`, `.first` and `pull-one` scan only as far as they
need; `for`, `.map`, `.grep`, `.elems` and the other full reads still scan the
subject once, as before (#9929).
