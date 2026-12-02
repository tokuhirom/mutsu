# Slipping a Failure throws its exception

`|$f` is `$f.Slip`. A Failure answers that method call by throwing its exception, whether it was handled or not. mutsu instead built a one-item Slip around the Failure, so `my $f = Failure.new("q"); my $x = |$f` went on with a `Slip` where rakudo dies with `q`. The same happened in an argument list (`g(|$f)`), in a list (`1, |$f`) and under `use fatal`.

The slip operator now throws the Failure's exception (#19958). Slipping `Nil`, a List or any other value is unchanged.
