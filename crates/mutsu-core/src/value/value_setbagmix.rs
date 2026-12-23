use super::*;

impl BagData {
    pub fn new(counts: HashMap<String, NumBigInt>) -> Self {
        BagData {
            counts,
            original_keys: None,
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    pub fn with_original_keys(counts: HashMap<String, NumBigInt>, original_keys: ValueMap) -> Self {
        BagData {
            counts,
            original_keys: Some(original_keys),
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    /// Whether container *type* metadata (element/key/declared type) is attached.
    pub fn has_type_meta(&self) -> bool {
        self.value_type.is_some() || self.key_type.is_some() || self.declared_type.is_some()
    }

    /// Get the original Value for a key. Store keys are `value_which_key`
    /// strings: a plain-Str element is not recorded in `original_keys` (its
    /// `"Str|<s>"` key decodes losslessly), so strip that prefix here; the
    /// bare-string fallback only remains for legacy display-keyed stores.
    pub fn typed_key(&self, str_key: &str) -> Value {
        if let Some(ref orig) = self.original_keys
            && let Some(v) = orig.get(str_key)
        {
            return v.clone();
        }
        if let Some(s) = str_key.strip_prefix("Str|") {
            return Value::str(s.to_string());
        }
        Value::str(str_key.to_string())
    }
}

impl Deref for BagData {
    type Target = HashMap<String, NumBigInt>;
    fn deref(&self) -> &Self::Target {
        &self.counts
    }
}

impl DerefMut for BagData {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.counts
    }
}

impl PartialEq for BagData {
    fn eq(&self, other: &Self) -> bool {
        self.counts == other.counts
    }
}

impl SetData {
    pub fn new(elements: HashSet<String>) -> Self {
        SetData {
            elements,
            original_keys: None,
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    pub fn with_original_keys(elements: HashSet<String>, original_keys: ValueMap) -> Self {
        SetData {
            elements,
            original_keys: Some(original_keys),
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    /// Whether container *type* metadata (element/key/declared type) is attached.
    pub fn has_type_meta(&self) -> bool {
        self.value_type.is_some() || self.key_type.is_some() || self.declared_type.is_some()
    }

    /// Get the original Value for a key. Store keys are `value_which_key`
    /// strings: a plain-Str element is not recorded in `original_keys` (its
    /// `"Str|<s>"` key decodes losslessly), so strip that prefix here; the
    /// bare-string fallback only remains for legacy display-keyed stores.
    pub fn typed_key(&self, str_key: &str) -> Value {
        if let Some(ref orig) = self.original_keys
            && let Some(v) = orig.get(str_key)
        {
            return v.clone();
        }
        if let Some(s) = str_key.strip_prefix("Str|") {
            return Value::str(s.to_string());
        }
        Value::str(str_key.to_string())
    }
}

impl Deref for SetData {
    type Target = HashSet<String>;
    fn deref(&self) -> &Self::Target {
        &self.elements
    }
}

impl DerefMut for SetData {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.elements
    }
}

impl PartialEq for SetData {
    fn eq(&self, other: &Self) -> bool {
        self.elements == other.elements
    }
}

impl MixData {
    pub fn new<W: Into<MixWeight>>(weights: HashMap<String, W>) -> Self {
        MixData {
            weights: weights.into_iter().map(|(k, w)| (k, w.into())).collect(),
            original_keys: None,
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    pub fn with_original_keys<W: Into<MixWeight>>(
        weights: HashMap<String, W>,
        original_keys: ValueMap,
    ) -> Self {
        MixData {
            weights: weights.into_iter().map(|(k, w)| (k, w.into())).collect(),
            original_keys: Some(original_keys),
            value_type: None,
            key_type: None,
            declared_type: None,
            which_id: Default::default(),
        }
    }

    /// Whether container *type* metadata (element/key/declared type) is attached.
    pub fn has_type_meta(&self) -> bool {
        self.value_type.is_some() || self.key_type.is_some() || self.declared_type.is_some()
    }

    /// Get the original Value for a key. Store keys are `value_which_key`
    /// strings: a plain-Str element is not recorded in `original_keys` (its
    /// `"Str|<s>"` key decodes losslessly), so strip that prefix here; the
    /// bare-string fallback only remains for legacy display-keyed stores.
    pub fn typed_key(&self, str_key: &str) -> Value {
        if let Some(ref orig) = self.original_keys
            && let Some(v) = orig.get(str_key)
        {
            return v.clone();
        }
        if let Some(s) = str_key.strip_prefix("Str|") {
            return Value::str(s.to_string());
        }
        Value::str(str_key.to_string())
    }
}

impl Deref for MixData {
    type Target = HashMap<String, MixWeight>;
    fn deref(&self) -> &Self::Target {
        &self.weights
    }
}

impl DerefMut for MixData {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.weights
    }
}

impl PartialEq for MixData {
    fn eq(&self, other: &Self) -> bool {
        self.weights == other.weights
    }
}
