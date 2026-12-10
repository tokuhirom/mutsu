# An anonymous `my enum` installs nothing in its package

`my enum <A Body>` used to parse as a package-scoped anonymous enum, so it
installed `Pkg::A` and `Pkg::Body` and a qualified `Pkg::Body` then named the
enum key instead of the package's own `class Body`. The `my` now reaches the
declaration, as for a named `my enum`, and registration binds no
package-qualified key for a `my` enum. Its keys also leave with their block.

HTTP::Request::Supply's `parse-http` declares `my enum <RequestLine Header
Body Close>` and then tests `$class ~~ HTTP::Request::Supply::Body` to decide
whether a request has a body to decode; that test was False, so every request
body came out empty.
