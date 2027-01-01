# `.map` blocks that answer a variable around them

`@a.map({ $w })` and `@a.map(-> $v { $w })` call their block without a full
call frame per element, and the results are the variable's container also when
the variable is bound to an array element.
