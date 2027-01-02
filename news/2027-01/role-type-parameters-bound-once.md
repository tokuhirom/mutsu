# Calling a method that uses its role's type parameters is a little faster

A method of `role R[::T]` that names `T` had `T` stored twice on every call,
once for the class and once for the method. It is stored once now.
