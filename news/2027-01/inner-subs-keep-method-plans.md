# Calling a routine that declares a `my sub` no longer slows the method calls around it

Each call of such a routine made the next call of every method in the program decide again what to run and compile it again. Installing and dropping an inner sub now leaves methods alone.
