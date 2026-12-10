use Test;

plan 7;

# A `where { ... }` block whose statement is a smartmatch with a
# WhateverCode on its left is not a double closure: `~~` does not curry, so
# the block runs the smartmatch (LLVM: `where {*.all ~~ LLVM::ValueMetadataEntry}`).
sub f(@e where {*.all ~~ Int}) { 'called' }
throws-like { f([1, 2]) }, X::TypeCheck::Binding::Parameter,
    'the block runs: a WhateverCode never smartmatches Int';

sub g($x where { .so ~~ Bool }) { 'ok' }
is g(1), 'ok', 'a method-call smartmatch in a where block';

# A bare `*` on the left still makes the whole block a WhateverCode.
throws-like 'sub h($x where {* ~~ Int}) { }', X::Syntax::Malformed,
    message => /'Malformed double closure'/, '{* ~~ Int} is a double closure';

throws-like 'sub h($x where {*.so}) { }', X::Syntax::Malformed,
    message => /'Malformed double closure'/, '{*.so} is a double closure';

# `!~~` does curry a WhateverCode on its left.
throws-like 'sub h($x where {*.so !~~ Int}) { }', X::Syntax::Malformed,
    message => /'Malformed double closure'/, '{*.so !~~ Int} is a double closure';

isa-ok {*.all ~~ Int}, Block, 'a bare block of the same shape is a Block';
isa-ok (*.so !~~ Int), WhateverCode, '!~~ curries its WhateverCode left side';
