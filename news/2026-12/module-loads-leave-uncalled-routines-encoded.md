# Loading a module leaves more of it unread

The body of a `multi` candidate a module declares is no longer decoded when the module
loads, only when the candidate is called, and the names a precompiled module holds are
registered as they are read instead of all at once.
