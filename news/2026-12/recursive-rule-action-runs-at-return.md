# A recursive rule's action runs when the nested call returns

A rule that calls itself goes through the eager all-ends path. Since the fix
for #21970, that path kept all of a call's ends unreduced and left their
actions to the post-parse walk. A nested call's action therefore ran after
the enclosing rule's later subrules. Pod::Perl5::ToHTML tracks list depth in
its `over`/`back` actions, so a nested `=over` list came out unindented. The
REA-only sweep counted this as a regression. The highest-priority end, which
the caller enters first (and the only one a ratcheted caller keeps), now
reduces at once. The other ends stay unreduced, so the action still runs once
per call and not once per end.
