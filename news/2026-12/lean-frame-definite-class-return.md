# Methods returning `--> Class:D` take the lean method frame

A method whose return type is a user class with the `:D` smiley (`method grow(--> Node:D)`) now
runs in the lean method frame, as one with `--> Node` already did; the result is still checked on
every call, and anything other than an instance of exactly that class takes the full return check.
Every method with a return type also stops hashing the type's spelling on each call to find its
cached return check. A `--> Node:D` method went from 16.5k to 11.7k instructions per call; the
a-star search of Anton's Grid-graph benchmark (40x40) runs 3.0% fewer instructions overall (#18267).
