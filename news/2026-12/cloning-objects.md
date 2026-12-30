# Cloning objects costs less

`$obj.clone` on an object whose attributes hold values no longer copies the
declarations of its class first, and `@objects>>.clone` clones each object
directly instead of looking for a built-in method of that name.
