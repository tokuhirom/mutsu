# A Thread nobody finishes is joined once it is done

A `Thread.start` thread's join handle used to wait for a `.finish`/`.join`,
or for the join at the program's normal end. A fire-and-forget thread that
nothing finished stayed unjoined until the process ended, and an `exit` never
joined it at all. Its stack stayed mapped, and ThreadSanitizer reported each
one as a thread leak: about 120 on
`t/concurrency/thread-lock/lock-condition-signal-poll-boundary.t` (#18667).

A thread now queues its own id as the last step of its body. The next
`Thread.start` joins the queued threads that have exited. As the process ends
(by `exit`, an uncaught exception or the normal end), the finished threads are
joined, and the ones still running are detached, since `exit` does not wait for
them. A `.finish` on a thread that was already joined this way still answers
`True` and still counts the join in `Thread.usage`. ThreadSanitizer now
reports nothing on that file.
