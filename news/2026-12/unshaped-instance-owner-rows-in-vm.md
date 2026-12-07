# Unshaped instance methods use their native owner rows in the VM

Internal VM method calls on `IO::Special`, `Semaphore`, and `Thread` instances
now reach the same owner rows as ordinary method calls. An `IO::Path` subclass
also reaches its inherited path rows without entering the by-name interpreter
dispatcher. User methods and wrappers retain precedence.
