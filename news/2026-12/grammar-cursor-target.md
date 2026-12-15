# `self.target` in a grammar method

A grammar method called from a rule (an error helper such as
`<.error('...')>`) can read `self.target`, the subject text, as well as
`self.orig` and `self.pos`.
