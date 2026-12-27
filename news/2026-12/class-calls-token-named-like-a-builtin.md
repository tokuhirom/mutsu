# Character classes that call a token, look ahead or have an alias

- A grammar's own token that has the name of a built-in class (`token upper`)
  is called by `<+upper>` like a token of any other name (#24911). Its whole
  match counts; it was cut to one character.
- A token that matches the empty string takes away in `<-name>`, and
  `<-name +[1]>` unites the class with everything the token does not match.
- `<?+alpha>`, `<?-alpha>` and `<?+[a..z]>` look ahead at a class with a sign.
  They never matched.
- `<x=+alpha>`, `<x=-alpha>` and `<x=+:N>` capture what the class matches. They
  never matched, or died with "No such method '-alpha'".
