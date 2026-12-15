Configured `.hyper` and `.race` calls now go through the receiver's method
rows. User-defined Iterables use their own iterator with the requested batch
and degree, and scalar receivers without the methods raise
`X::Method::NotFound`.
