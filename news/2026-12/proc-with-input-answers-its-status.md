# A Proc with `:in` answers its status

`$proc.so`, `+$proc` and a sunk `$proc.in.close` answered as if the program had
not run when it was started with `:in`. They now wait for the program and
answer its exit code; a failed program throws `X::Proc::Unsuccessful` in sink
context. `run('no-such-program', :in)` has an `.in` to close.
