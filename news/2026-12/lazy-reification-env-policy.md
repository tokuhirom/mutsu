Lazy method dispatch now shares one policy for retaining caller writes when
forcing a whole receiver. Both VM method-call forms and the runtime lazy
receiver use the same method table.
