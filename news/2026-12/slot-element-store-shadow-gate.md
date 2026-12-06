# Keep the shadow-slot gate on named element stores

The legacy shadow-slot resolution now runs only when an element store resolves its target by name. A store into a local declared by the running code already uses the declaring slot, so it no longer computes the by-name fallback slots. The existing slot and env-mirror cases remain covered, with an additional package-variable case for the named path.
