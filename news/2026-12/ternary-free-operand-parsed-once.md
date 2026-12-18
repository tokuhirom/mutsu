# Expressions without `??` are parsed once

The expression parser first reads an operand as the condition of a possible `?? !!`. When no `??`
followed, it threw that result away and parsed the same text again from the start through the
assignment and list-operator levels. Now, when the operand already ends the expression (the text
after it is `;`, a closing bracket, or the end of the input), the first result is kept. This
removes about a quarter of the parse time of a short `EVAL` string (#22586), and helps every
statement of every program.
