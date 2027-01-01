# An EVAL in a hot loop runs once

An `EVAL` in a scope that declares a `sub` ran a second time once its loop or
routine was compiled: `for ^600 { sub h { $c++ }; EVAL 'h()' }` counted too
far.
