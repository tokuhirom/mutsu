# A method no longer reads a closed block's constant

After `module N { our constant DateTime = 7 }`, a method of a later class
that names `DateTime` got `Nil` instead of the core `DateTime` type. The
method was compiled to read the slot of every constant the program had
declared so far, including ones in blocks that had already closed, and that
slot is empty when the method runs. A method now only closes over the
constants still in scope where its class is declared (#22972).
