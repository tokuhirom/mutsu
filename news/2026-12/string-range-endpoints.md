# String endpoints in numeric ranges

Numeric ranges accept numeric strings as their upper endpoint. In particular, `^"3"` and
`0..^"3"` both select the first three elements of a lazy array, including when the endpoint
comes from a command-line argument. String ranges retain their original endpoints.
