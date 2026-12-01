A closure that names an already declared type now keeps that type when a later
sigilless declaration in the creating block shadows its spelling. The closure
continues to resolve the original type after the block exits, while code
written after the declaration sees the sigilless binding.

Regression coverage: `t/lang/parsing/bareword-before-sigilless-shadow.t`.
