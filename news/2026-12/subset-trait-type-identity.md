Custom subset traits now receive the type created by the declaration. A
trait can attach metadata to the HOW of a lexical or package-qualified
subset and recover it when the program uses that type, including through a
closure's signature. (#21081)
