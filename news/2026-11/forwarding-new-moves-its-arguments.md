# Forwarding `new` and the bless lane hand their argument list to `bless`

A class's `method new(*%_) { self.bless(|%_, ...) }` runs as its `bless` call
(the forwarding-`new` kernel). That replay borrowed the call's arguments and
copied them into a second list for `bless`, and the native `bless` entry copied
that list again. The replay now takes the call's list, appends the extra named
arguments to it and moves it into `bless`. When the replay declines, the list goes
back to the method's own frame untouched. The bless lane (`self.bless(...)` on
a type object) likewise takes its arguments off the stack instead of copying
them. The check that the native `bless` applies is now asked before anything
is committed.
