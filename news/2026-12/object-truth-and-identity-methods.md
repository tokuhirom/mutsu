# `.so`, `.not`, `.item` and `.self` on objects take the short path

Calling `.so`, `.not`, `.item` or `.self` on an object or type object of a user
class walked the whole method lookup each time. The answer's source is now
remembered per type, as it already was for `.defined` and `.WHICH`. A class
with its own `Bool` or `defined` is still asked.
