# A subscript in a string is read like one outside it

`"@a[@b[0]]"` died because the interpolation ended the outer subscript at the first `]`. The subscript of an interpolated variable or method call is now read by the same parser as any other, so brackets nest, `"@m[1;0]"` and `"%h{'a';'b'}"` address two dimensions, `"@a[{ $_ - 1 }]"` calls the block with the number of elements, and a `}` or `]` inside a quoted key is part of the key.
