Inside `module Qi::User`, `$Log::v` no longer reads `$Qi::Log::v` just
because the two modules share a prefix. Declaring both modules inside
the body of `module Qi` still makes the short name visible (#24689).
