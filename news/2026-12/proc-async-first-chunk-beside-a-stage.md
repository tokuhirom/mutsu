# A `whenever` on `Proc::Async` output keeps its first chunk

In a `react` with one `whenever` on `$proc.stdout` and another on a stage over
it (`$proc.stdout.lines.tail(1)`), the first one could miss what the process
wrote first when the machine was busy.
