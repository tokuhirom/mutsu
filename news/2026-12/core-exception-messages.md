# Core exceptions a program builds itself answer rakudo's message

`X::Adverb.new(...).message`, `X::Comp::NYI.new(...).message` and those of about 250 other core exception classes died with "Stub code executed" or answered an empty string. They now give the text rakudo gives, including the suggestion lists, the wrapped long lines and `X::Undeclared::Symbols` built from its hashes.
