# A closure value makes less when it is created

Each closure value used to allocate a record for what may later be attached to it (a
wrapper, a role, a new name) and a copy of its file name. The record is now made when
something is first attached or the value is first copied, and the file name is shared.
An untyped signature is also no longer searched for types at every creation (#23858).
