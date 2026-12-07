# Inherited `X::AdHoc` methods use receiver-state rows

`X::AdHoc` subclasses now resolve their inherited payload and text methods
through shared receiver-state handler rows in both native and by-name dispatch.
