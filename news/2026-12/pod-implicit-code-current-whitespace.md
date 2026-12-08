# Implicit Pod code blocks follow RakuAST's current-whitespace rule

mutsu decided whether an indented Pod paragraph is an implicit code block
with the legacy grammar's `$*VMARGIN`: any text-bearing directive, including
an abbreviated `    =head1 X`, moved the margin to its own indentation, so
the paragraph after it at the same indentation was a `Para`. rakudo's
RakuAST frontend (`interpret-implicit-code-blocks`) instead tracks a
*current whitespace*: a nested block sets it to its first paragraph's
indentation relative to its own margin (so `=head1 X` starts afresh and
`=for head1` with deeper text moves it), and each paragraph that differs
from it becomes code and the new current whitespace. Code also keeps
collecting across a blank line when the next line is indented deeper.
Exposed by the roast refresh that dropped the rakudo TODO on
`S26-documentation/04-code.t`; `t/lang/pod-implicit-code-vmargin.t` now pins
rakudo 2026.11's answers.
