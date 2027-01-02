sub EXPORT(|) { my &f = { "hooked" }; Map.new("&hooked" => &f) }
